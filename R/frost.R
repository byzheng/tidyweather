#' Daily frost duration and sum
#'
#' Calculate frost from sub-daily temperatures over local true solar days.
#' [center_time()] aligns solar noon to 12:00; dates and midnight boundaries
#' are taken from the resulting solar-aligned UTC frame, independently of
#' the time zone used to display the input timestamps. Solar noon uses the
#' approximate equation of time in [center_time()].
#'
#' Each recorded temperature is held constant until the next usable
#' observation; temperatures are not interpolated. Intervals crossing a
#' solar-day boundary are split between days. A day is complete only when
#' usable observations bracket both boundaries and every intervening
#' observation interval is at most `max_gap`. Incomplete days are omitted
#' with a warning. Missing temperatures are not usable observations and
#' missing timestamps are ignored.
#'
#' @param data A non-empty data frame, optionally grouped by site.
#' @param timestamp,temperature <[`tidy-select`][dplyr::dplyr_tidy_select]>
#'   Columns containing POSIXct timestamps and numeric temperatures.
#' @param latitude,longitude Site coordinates in degrees, as numbers or
#'   columns with one unique value per group. Longitude determines solar time;
#'   latitude is validated for consistency with other site-based functions.
#' @param threshold Frost threshold in degrees Celsius. Defaults to 0;
#'   temperatures exactly equal to the threshold are not frost.
#' @param max_gap Maximum interval in seconds between usable observations.
#'   Defaults to 1200 seconds (20 minutes).
#'
#' @return A tibble with grouping columns, `date`, and `frost_duration` in
#'   hours or `frost_sum` in degrees Celsius days. Frost sum is the sum of
#'   `(threshold - temperature) * interval / 24 hours` over frost intervals.
#' @examples
#' times <- as.POSIXct("2021-06-20", tz = "UTC") + 0:96 * 3600
#' weather <- data.frame(timestamp = times,
#'                       temperature = 2 + 5 * cos(2 * pi * (0:96 - 15) / 24))
#' frost_duration(weather, timestamp, temperature, -27.5, 153, max_gap = 3600)
#' frost_sum(weather, timestamp, temperature, -27.5, 153, max_gap = 3600)
#' @export
frost_duration <- function(data, timestamp, temperature, latitude, longitude,
                           threshold = 0, max_gap = 1200) {
    frost_daily(data, rlang::enquo(timestamp), rlang::enquo(temperature),
                rlang::enquo(latitude), rlang::enquo(longitude),
                threshold, max_gap, "frost_duration")
}

#' @rdname frost_duration
#' @export
frost_sum <- function(data, timestamp, temperature, latitude, longitude,
                      threshold = 0, max_gap = 1200) {
    frost_daily(data, rlang::enquo(timestamp), rlang::enquo(temperature),
                rlang::enquo(latitude), rlang::enquo(longitude),
                threshold, max_gap, "frost_sum")
}

frost_daily <- function(data, ts_quo, temp_quo, lat_quo, lon_quo,
                        threshold, max_gap, output) {
    if (!is.data.frame(data) || nrow(data) < 1L) {
        stop("data must be a non-empty data frame")
    }
    if (rlang::quo_is_missing(ts_quo) || rlang::quo_is_missing(temp_quo)) {
        stop("timestamp and temperature columns must be specified")
    }
    if (rlang::quo_is_missing(lat_quo) || rlang::quo_is_missing(lon_quo) ||
        rlang::quo_is_null(lat_quo) || rlang::quo_is_null(lon_quo)) {
        stop("latitude and longitude must be specified")
    }
    if (!is.numeric(threshold) || length(threshold) != 1L ||
        !is.finite(threshold)) {
        stop("threshold must be a single finite number")
    }
    if (!is.numeric(max_gap) || length(max_gap) != 1L ||
        !is.finite(max_gap) || max_gap <= 0) {
        stop("max_gap must be a single positive finite number of seconds")
    }
    if (dplyr::is_grouped_df(data)) {
        return(dplyr::group_modify(data, function(df, key) {
            frost_daily(df, ts_quo, temp_quo, lat_quo, lon_quo,
                        threshold, max_gap, output)
        }, .keep = TRUE))
    }

    pick <- function(quo, name) {
        loc <- tidyselect::eval_select(quo, data)
        if (length(loc) != 1L) {
            stop(name, " must select exactly one column")
        }
        data[[loc]]
    }
    single_value <- function(quo, name) {
        value <- rlang::eval_tidy(quo, data)
        if (!is.numeric(value)) {
            stop(name, " must be numeric")
        }
        value <- unique(value[!is.na(value)])
        if (length(value) != 1L) {
            stop(name, " must be a single unique value (one per group)")
        }
        value
    }
    times <- pick(ts_quo, "timestamp")
    temp <- pick(temp_quo, "temperature")
    latitude <- validate_latitude(single_value(lat_quo, "latitude"))
    longitude <- validate_longitude(single_value(lon_quo, "longitude"))
    if (!inherits(times, "POSIXct")) {
        stop("timestamp must be a POSIXct column")
    }
    if (!is.numeric(temp)) {
        stop("temperature must be a numeric column")
    }
    if (any(!is.finite(as.numeric(times)[!is.na(times)])) ||
        any(!is.finite(temp[!is.na(temp)]))) {
        stop("non-missing timestamps and temperatures must be finite")
    }
    present <- !is.na(times)
    if (!any(present & !is.na(temp))) {
        stop("no non-missing timestamp and temperature pairs")
    }
    times <- times[present]
    temp <- temp[present]
    ord <- order(times)
    times <- times[ord]
    temp <- temp[ord]
    if (anyDuplicated(as.numeric(times))) {
        stop("timestamps must not contain duplicates")
    }
    solar_times <- as.POSIXct(as.numeric(times), origin = "1970-01-01", tz = "UTC")
    shifted <- as.numeric(center_time(solar_times, as = 12, to = "rise",
                                      latitude = latitude, longitude = longitude))
    if (any(diff(shifted) <= 0)) {
        stop("solar-aligned timestamps must be strictly increasing")
    }
    days <- seq(floor(min(shifted) / 86400), floor(max(shifted) / 86400))
    usable <- !is.na(temp)
    seconds <- as.numeric(times[usable])
    shifted <- shifted[usable]
    temp <- temp[usable]

    calculate_day <- function(day) {
        start <- day * 86400
        end <- start + 86400
        if (length(shifted) < 2L || shifted[1L] > start ||
            shifted[length(shifted)] < end) {
            return(NA_real_)
        }
        first <- findInterval(start, shifted)
        last <- findInterval(end, shifted)
        if (shifted[last] == end) {
            last <- last - 1L
        }
        index <- seq.int(first, last)
        elapsed <- seconds[index + 1L] - seconds[index]
        if (any(elapsed > max_gap)) {
            return(NA_real_)
        }
        # Split an observed interval at solar midnight, preserving elapsed time.
        fraction <- (pmin(shifted[index + 1L], end) -
                     pmax(shifted[index], start)) /
                    (shifted[index + 1L] - shifted[index])
        frost <- temp[index] < threshold
        duration <- elapsed * fraction
        if (output == "frost_duration") {
            sum(duration[frost]) / 3600
        } else {
            sum((threshold - temp[index][frost]) * duration[frost]) / 86400
        }
    }
    values <- vapply(days, calculate_day, numeric(1))
    dates <- as.Date(days, origin = "1970-01-01")
    if (anyNA(values)) {
        warning("incomplete solar days omitted: ",
                paste(format(dates[is.na(values)]), collapse = ", "),
                call. = FALSE)
    }
    result <- tibble::tibble(date = dates[!is.na(values)])
    result[[output]] <- values[!is.na(values)]
    result
}
