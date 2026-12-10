#' Daily frost duration and sum
#'
#' Calculate frost from sub-daily temperatures during the night around each
#' sunrise. The window runs from 12 hours before sunrise to 6 hours after
#' sunrise, and is labelled with the local date of that sunrise. The
#' conventional sunrise angle of 0.833 degrees below the horizon is used.
#' Sunrise dates use a fixed time zone derived from longitude, independently
#' of the time zone used to display the input timestamps.
#'
#' [maximum_temperature()] checks for days with a maximum below `threshold`;
#' these cause an error because frost can extend outside the night window.
#' Its BoM maximum covers 9 am on the labelled date to 9 am the next day in
#' local standard time, not a midnight-to-midnight calendar day. A frost
#' window is omitted if its corresponding daily maximum is unavailable.
#' Consequently these functions currently support the Australian locations
#' accepted by [maximum_temperature()].
#'
#' Each recorded temperature is held constant until the next usable
#' observation; temperatures are not interpolated. Intervals crossing a
#' window boundary are split at the boundary. Each window is complete only
#' when usable observations bracket both boundaries and every intervening
#' observation interval is at most `max_gap`. Incomplete windows are omitted
#' with a warning. The daytime gap between consecutive windows is excluded.
#' Missing temperatures are not usable observations and missing timestamps
#' are ignored.
#'
#' @param data A non-empty data frame, optionally grouped by site.
#' @param timestamp,temperature <[`tidy-select`][dplyr::dplyr_tidy_select]>
#'   Columns containing POSIXct timestamps and numeric temperatures.
#' @param latitude,longitude Site coordinates in degrees, as numbers or
#'   columns with one unique value per group. Both determine sunrise and the
#'   standard time used for daily maximum temperatures.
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
    maxima <- maximum_temperature(
        data, timestamp = !!ts_quo, temperature = !!temp_quo,
        latitude = latitude, longitude = longitude, max_gap = max_gap
    )
    below <- maxima$date[maxima$temperature < threshold]
    if (length(below)) {
        stop("daily maximum temperature is below the frost threshold on: ",
             paste(format(below), collapse = ", "), call. = FALSE)
    }

    # A fixed longitude-based zone keeps the sunrise's local date independent
    # of the input time zone and daylight-saving transitions.
    offset <- round(longitude / 15)
    timezone <- if (offset == 0) "UTC" else sprintf("Etc/GMT%+d", -offset)
    local_dates <- as.Date(format(times, "%Y-%m-%d", tz = timezone))
    dates <- seq(min(local_dates) - 1, max(local_dates) + 1, by = "day")
    noon <- as.POSIXct(paste(dates, "12:00:00"), tz = timezone)
    centered <- center_time(noon, as = 12, to = "rise", latitude = latitude,
                            longitude = longitude, angle = 0.833)
    # Recover the sunrise instant from the shift that places it at noon.
    sunrise <- 2 * as.numeric(noon) - as.numeric(centered)
    starts <- sunrise - 12 * 3600
    ends <- sunrise + 6 * 3600
    overlaps <- starts < max(as.numeric(times)) & ends > min(as.numeric(times))
    dates <- dates[overlaps]
    starts <- starts[overlaps]
    ends <- ends[overlaps]
    usable <- !is.na(temp)
    seconds <- as.numeric(times[usable])
    temp <- temp[usable]

    calculate_day <- function(i) {
        start <- starts[i]
        end <- ends[i]
        if (length(seconds) < 2L || seconds[1L] > start ||
            seconds[length(seconds)] < end) {
            return(NA_real_)
        }
        first <- findInterval(start, seconds)
        last <- findInterval(end, seconds)
        if (seconds[last] == end) {
            last <- last - 1L
        }
        index <- seq.int(first, last)
        elapsed <- seconds[index + 1L] - seconds[index]
        if (any(elapsed > max_gap)) {
            return(NA_real_)
        }
        # Split observed intervals at the sunrise-window boundaries.
        duration <- pmin(seconds[index + 1L], end) -
                    pmax(seconds[index], start)
        frost <- temp[index] < threshold
        if (output == "frost_duration") {
            sum(duration[frost]) / 3600
        } else {
            sum((threshold - temp[index][frost]) * duration[frost]) / 86400
        }
    }
    values <- vapply(seq_along(dates), calculate_day, numeric(1))
    missing_maximum <- !dates %in% maxima$date
    values[missing_maximum] <- NA_real_
    if (anyNA(values)) {
        warning("incomplete frost windows or unavailable daily maxima omitted: ",
                paste(format(dates[is.na(values)]), collapse = ", "),
                call. = FALSE)
    }
    result <- tibble::tibble(date = dates[!is.na(values)])
    result[[output]] <- values[!is.na(values)]
    result
}
