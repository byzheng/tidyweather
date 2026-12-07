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
#' Shifting makes the first and last dates partial, so their minima (and lags)
#' may be unreliable and can trigger the warning.
#'
#' @param data A non-empty data frame containing timestamps and temperatures.
#' @param timestamp,temperature <[`tidy-select`][dplyr::dplyr_tidy_select]>
#'   Columns containing `POSIXct` timestamps and numeric temperatures. Each
#'   must identify exactly one column. Default to columns named `timestamp`
#'   and `temperature`.
#' @param offset Optional single number of hours (method 2) by which
#'   timestamps are shifted back before grouping by date.
#' @param latitude,longitude Optional site coordinates in degrees (method 3).
#'   Both must be supplied together. Not combinable with `offset`.
#' @param max_lag Maximum acceptable absolute lag in hours between the times
#'   of minima on consecutive dates; defaults to 3.
#' @param ... Additional arguments passed to [center_time()] (e.g. `angle`).
#'
#' @return A tibble with one row per date: `date` (the grouping date, in the
#'   shifted frame), `temperature` (minimum), `timestamp` (original timestamp
#'   of the minimum), `shifted_timestamp` (timestamp used for grouping),
#'   `hour` (decimal clock hour of the shifted timestamp), `lag` (hours
#'   relative to the previous date's minimum, `NA` unless dates are
#'   consecutive) and `lag_ok` (`FALSE` if `abs(lag) > max_lag`). Ties use the
#'   earliest timestamp. Missing temperatures or timestamps are ignored.
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:47 * 3600
#' weather <- data.frame(timestamp = times,
#'                       temperature = 15 + 5 * cos(2 * pi * (0:47 - 18) / 24))
#' minimum_temperature(weather)
#' minimum_temperature(weather, offset = 6)
#' minimum_temperature(weather, latitude = -27.5, longitude = 153)
#' @export
minimum_temperature <- function(data, timestamp = timestamp,
                                temperature = temperature,
                                offset = NULL, latitude = NULL,
                                longitude = NULL, max_lag = 3, ...) {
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

    keep <- !is.na(times) & !is.na(temp)
    if (!any(keep)) {
        stop("no non-missing timestamp and temperature pairs")
    }
    times <- times[keep]
    temp <- temp[keep]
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

    # Order by temperature then time so the earliest tied minimum is first.
    ord <- order(date, temp, as.numeric(shifted))
    first <- !duplicated(date[ord])
    idx <- ord[first]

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
    result$lag <- NA_real_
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
