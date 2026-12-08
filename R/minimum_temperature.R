#' Daily minimum temperature from sub-daily records
#'
#' Safely calculate daily minimum temperatures. Grouping by calendar date can
#' select a late-night value (e.g. 23:59) that is lower than the temperature
#' around sunrise. Three methods are available:
#'
#' 1. Default: group by calendar date in the time zone of `timestamp`.
#' 2. `offset`: shift timestamps back by a fixed number of hours (e.g. 6)
#'    before grouping by date.
#' 3. `latitude` and `longitude`: use [center_time()] to centre sunrise at
#'    12:00 before grouping by date.
#'
#' The timestamp of each minimum is stored. Consecutive daily minima
#' should occur at similar times, so the lag between the clock times of
#' consecutive minima (in the shifted frame, for consecutive dates only) is
#' calculated and a warning is issued when it exceeds `max_lag`.
#'
#' A day is complete when usable observations cover it with no gap longer
#' than `max_gap`, including the gaps from midnight to the first observation
#' and from the last observation to the following midnight. Completeness is
#' checked in the shifted time frame, using local day boundaries (including
#' daylight-saving transitions). This checks sampling coverage, not whether
#' an unobserved temperature was lower. Incomplete days are omitted with a warning.
#' A minimum at the first or last timestamp of the input series is also
#' omitted with a warning, even if its day passes the coverage check.
#'
#' @param data A non-empty data frame containing timestamps and temperatures.
#' @param timestamp,temperature <[`tidy-select`][dplyr::dplyr_tidy_select]>
#'   Columns containing `POSIXct` timestamps and numeric temperatures. Each
#'   must identify exactly one column. Default to columns named `timestamp`
#'   and `temperature`.
#' @param offset Optional single number of hours (method 2) by which
#'   timestamps are shifted back before grouping by date.
#' @param latitude,longitude <[`tidy-select`][dplyr::dplyr_tidy_select]>
#'   Optional site coordinates in degrees (method 3). Can be column selectors
#'   (like `timestamp` and `temperature`) or numeric values. When specified as
#'   selectors, they must identify exactly one column containing a single value
#'   per group. Both must be supplied together. Not combinable with `offset`.
#' @param max_lag Maximum acceptable absolute lag in hours between the times
#'   of minima on consecutive dates; defaults to 3.
#' @param max_gap Maximum gap in seconds between usable observations or
#'   between a day boundary and its nearest observation. Defaults to 1200
#'   seconds (20 minutes). Use a value appropriate for the sampling interval.
#' @param ... Additional arguments passed to [center_time()] (e.g. `angle`).
#'
#' @return A tibble with one row per date: `date` (the grouping date, in the
#'   shifted frame), `temperature` (minimum), `timestamp` (original timestamp
#'   of the minimum), `shifted_timestamp` (timestamp used for grouping),
#'   `hour` (decimal clock hour of the shifted timestamp), `lag` (hours
#'   relative to the previous date's minimum, `NA` unless dates are
#'   consecutive) and `lag_ok` (`FALSE` if `abs(lag) > max_lag`). Ties use the
#'   earliest timestamp. Missing temperatures are not usable observations;
#'   missing timestamps are ignored.
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:47 * 3600
#' weather <- data.frame(timestamp = times,
#'                       temperature = 15 + 5 * cos(2 * pi * (0:47 - 18) / 24))
#' minimum_temperature(weather, max_gap = 3600)
#' minimum_temperature(weather, offset = 6, max_gap = 3600)
#' minimum_temperature(weather, latitude = -27.5, longitude = 153, max_gap = 3600)
#' 
#' # Using latitude and longitude as columns with group_by:
#' weather$latitude <- -27.5
#' weather$longitude <- 153
#' weather |>
#'   minimum_temperature(latitude = latitude, longitude = longitude, max_gap = 3600)
#' 
#' sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
#' if (file.exists(sub_daily)) {
#'     library(ggplot2)
#'     weather <- read.csv(sub_daily)
#'     weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
#'     mint <- minimum_temperature(weather, max_gap = 3600)
#'     weather |>
#'        ggplot() +
#'        geom_line(aes(x = timestamp, y = temperature),color = "gray") +
#'        geom_point(aes(x = timestamp, y = temperature), 
#'            data = mint, size = 4) +
#'        labs(
#'            x = "Timestamp",
#'            y = "Temperature (°C)"
#'        ) +
#'        scale_shape_manual(values = c("New" = 25, "Old" = 24)) +
#'        theme_bw() +
#'        theme(legend.position = "inside",
#'            legend.position.inside = c(0.8, 0.8))
#' }
#' @export
minimum_temperature <- function(data, timestamp = timestamp,
                                temperature = temperature,
                                offset = NULL, latitude = NULL,
                                longitude = NULL, max_lag = 3,
                                max_gap = 1200, ...) {
    if (!is.data.frame(data) || nrow(data) < 1) {
        stop("data must be a non-empty data frame")
    }
    pick <- function(quo, name) {
        loc <- tidyselect::eval_select(quo, data)
        if (length(loc) != 1L) {
            stop(name, " must select exactly one column")
        }
        data[[loc]]
    }
    times <- pick(rlang::enquo(timestamp), "timestamp")
    temp <- pick(rlang::enquo(temperature), "temperature")

    # Handle latitude and longitude as either column selectors or numeric values
    lat_quo <- rlang::enquo(latitude)
    lon_quo <- rlang::enquo(longitude)
    
    if (!rlang::quo_is_null(lat_quo)) {
        lat_col <- tryCatch(
            pick(lat_quo, "latitude"),
            error = function(e) NULL
        )
        
        if (is.null(lat_col)) {
            if (is.numeric(latitude) && length(latitude) == 1L && !is.na(latitude)) {
                lat_val <- latitude
            } else {
                stop("latitude must be either a column name or a single numeric value")
            }
        } else {
            if (!is.numeric(lat_col)) {
                stop("latitude column must be numeric")
            }
            lat_val <- unique(lat_col[!is.na(lat_col)])
            if (length(lat_val) != 1L) {
                stop("latitude column must contain a single unique value per group")
            }
        }
        latitude <- lat_val
    }
    
    if (!rlang::quo_is_null(lon_quo)) {
        lon_col <- tryCatch(
            pick(lon_quo, "longitude"),
            error = function(e) NULL
        )
        
        if (is.null(lon_col)) {
            if (is.numeric(longitude) && length(longitude) == 1L && !is.na(longitude)) {
                lon_val <- longitude
            } else {
                stop("longitude must be either a column name or a single numeric value")
            }
        } else {
            if (!is.numeric(lon_col)) {
                stop("longitude column must be numeric")
            }
            lon_val <- unique(lon_col[!is.na(lon_col)])
            if (length(lon_val) != 1L) {
                stop("longitude column must contain a single unique value per group")
            }
        }
        longitude <- lon_val
    }

    if (!inherits(times, "POSIXct")) {
        stop("timestamp must be a POSIXct column")
    }
    if (!is.numeric(temp)) {
        stop("temperature must be a numeric column")
    }
    if (!is.numeric(max_lag) || length(max_lag) != 1L || is.na(max_lag) ||
        max_lag < 0) {
        stop("max_lag must be a single non-negative number")
    }
    if (!is.numeric(max_gap) || length(max_gap) != 1L ||
        !is.finite(max_gap) || max_gap <= 0) {
        stop("max_gap must be a single positive finite number of seconds")
    }
    use_solar <- !is.null(latitude) || !is.null(longitude)
    if (use_solar && (is.null(latitude) || is.null(longitude))) {
        stop("latitude and longitude must be supplied together")
    }
    if (use_solar && !is.null(offset)) {
        stop("offset cannot be combined with latitude and longitude")
    }
    if (!is.null(offset) && (!is.numeric(offset) || length(offset) != 1L ||
                            !is.finite(offset))) {
        stop("offset must be a single finite number of hours")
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
    tz <- attr(times, "tzone")
    if (is.null(tz) || identical(tz, "")) {
        tz <- Sys.timezone()
    }

    shifted <- if (use_solar) {
        center_time(times, as = 12, to = "rise",
                    latitude = latitude, longitude = longitude, ...)
    } else if (!is.null(offset)) {
        times - offset * 3600
    } else {
        times
    }
    date <- as.Date(format(shifted, "%Y-%m-%d", tz = tz))
    days <- seq(min(date), max(date), by = "day")
    boundaries <- as.POSIXct(paste(c(days, max(days) + 1), "00:00:00"),
                             tz = tz)
    if (anyNA(boundaries) ||
        any(format(boundaries, "%Y-%m-%d %H:%M:%S", tz = tz) !=
            paste(c(days, max(days) + 1), "00:00:00"))) {
        stop("a required local day boundary does not exist in the timestamps time zone")
    }
    usable <- !is.na(temp)
    day_index <- match(date, days)
    observations <- split(as.numeric(shifted[usable]),
                          factor(day_index[usable], levels = seq_along(days)))
    complete <- vapply(seq_along(days), function(i) {
        values <- sort(observations[[i]])
        length(values) > 0L &&
            all(diff(c(as.numeric(boundaries[i]), values,
                       as.numeric(boundaries[i + 1L]))) <= max_gap)
    }, logical(1))
    if (any(!complete)) {
        warning("incomplete days omitted: ",
                paste(format(days[!complete]), collapse = ", "),
                call. = FALSE)
    }

    # Order by temperature then time so the earliest tied minimum is first.
    eligible <- which(usable & complete[day_index])
    ord <- eligible[order(date[eligible], temp[eligible],
                          as.numeric(shifted[eligible]))]
    first <- !duplicated(date[ord])
    idx <- ord[first]
    endpoints <- range(as.numeric(times))
    at_endpoint <- as.numeric(times[idx]) %in% endpoints
    if (any(at_endpoint)) {
        warning("days with a minimum at the first or last timestamp omitted: ",
                paste(format(date[idx[at_endpoint]]), collapse = ", "),
                call. = FALSE)
        idx <- idx[!at_endpoint]
    }

    result <- tibble::tibble(
        date = date[idx],
        temperature = temp[idx],
        timestamp = times[idx],
        shifted_timestamp = shifted[idx]
    )
    result$hour <- as.numeric(format(result$shifted_timestamp, "%H", tz = tz)) +
        as.numeric(format(result$shifted_timestamp, "%M", tz = tz)) / 60 +
        as.numeric(format(result$shifted_timestamp, "%S", tz = tz)) / 3600

    n <- nrow(result)
    result$lag <- rep(NA_real_, n)
    if (n > 1L) {
        consecutive <- as.numeric(diff(result$date)) == 1
        result$lag[-1L][consecutive] <- diff(result$hour)[consecutive]
    }
    result$lag_ok <- is.na(result$lag) | abs(result$lag) <= max_lag
    if (any(!result$lag_ok)) {
        warning(sum(!result$lag_ok), " daily minimum(s) differ by more than ",
                max_lag, " hours in time from the previous day: ",
                paste(format(result$date[!result$lag_ok]), collapse = ", "),
                call. = FALSE)
    }
    result
}
