#' Solar-aligned daily minimum temperature (internal)
#'
#' Used by the sunrise check in [check_sub_daily_temperature()]. Not exported.
#' Safely calculate daily minimum temperatures using solar-aligned days.
#' Sunset is centred at noon, which places day boundaries around local
#' sunrise. The same solar-day definition is used by [maximum_temperature()].
#' Solar dates are calculated independently of the time zone attribute on
#' `timestamp`.
#'
#' The timestamp of each minimum is stored. Consecutive daily minima should
#' occur at similar times, so the lag between their clock times in the shifted
#' solar frame is calculated for consecutive dates and a warning is issued
#' when it exceeds `max_lag`.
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
#'   For a grouped data frame (see [dplyr::group_by()]) the calculation is done
#'   separately for each group and the grouping columns are kept in the result.
#' @param timestamp,temperature <[`tidy-select`][dplyr::dplyr_tidy_select]>
#'   Required. Columns containing `POSIXct` timestamps and numeric
#'   temperatures. Each must identify exactly one column.
#' @param latitude,longitude Required site coordinates in degrees, given as a
#'   column name or a number. Each must resolve to one finite value per group.
#'   They are used to calculate solar events and must be supplied together.
#' @param max_lag Maximum acceptable absolute lag in hours between the times
#'   of minima on consecutive dates; defaults to 3.
#' @param max_gap Maximum gap in seconds between usable observations or
#'   between a day boundary and its nearest observation. Defaults to 1200
#'   seconds (20 minutes). Use a value appropriate for the sampling interval.
#' @param ... Additional arguments passed to [center_time()] (e.g. `angle`).
#'
#' @return A tibble with one row per solar-aligned date: `date` (the date in
#'   the shifted UTC frame), `temperature` (minimum), `timestamp` (original
#'   timestamp of the minimum), `shifted_timestamp` (timestamp used for
#'   grouping), `hour` (decimal clock hour of the shifted timestamp), `lag` (hours
#'   relative to the previous date's minimum, `NA` unless dates are
#'   consecutive) and `lag_ok` (`FALSE` if `abs(lag) > max_lag`). Ties use the
#'   earliest timestamp. Missing temperatures are not usable observations;
#'   missing timestamps are ignored.
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:47 * 3600
#' weather <- data.frame(timestamp = times,
#'                       temperature = 15 + 5 * cos(2 * pi * (0:47 - 18) / 24))
#' minimum_temperature(weather, timestamp, temperature, latitude = -27.5,
#'                     longitude = 153, max_gap = 3600)
#' 
#' # Coordinates from columns, calculated per site with group_by
#' two_sites <- rbind(
#'     cbind(weather, site = "A", lat = -27.5, lon = 153),
#'     cbind(weather, site = "B", lat = -28.5, lon = 152.5))
#' two_sites |>
#'     dplyr::group_by(site) |>
#'     minimum_temperature(timestamp, temperature,
#'                         latitude = lat, longitude = lon, max_gap = 3600)
#' 
#' sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
#' if (file.exists(sub_daily)) {
#'     library(ggplot2)
#'     weather <- read.csv(sub_daily)
#'     weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
#'     mint <- minimum_temperature(
#'         weather, timestamp, temperature,
#'         latitude = -35.1583, longitude = 147.4575, max_gap = 3600
#'     )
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
#' @noRd
minimum_temperature_internal <- function(data, timestamp,
                                temperature,
                                latitude, longitude, max_lag = 3,
                                max_gap = 1200, ...) {
    if (!is.data.frame(data) || nrow(data) < 1) {
        stop("data must be a non-empty data frame")
    }
    ts_quo <- rlang::enquo(timestamp)
    temp_quo <- rlang::enquo(temperature)
    lat_quo <- rlang::enquo(latitude)
    lon_quo <- rlang::enquo(longitude)
    if (rlang::quo_is_missing(ts_quo) || rlang::quo_is_missing(temp_quo)) {
        stop("timestamp and temperature columns must be specified")
    }
    if (rlang::quo_is_missing(lat_quo) || rlang::quo_is_missing(lon_quo) ||
        rlang::quo_is_null(lat_quo) || rlang::quo_is_null(lon_quo)) {
        stop("latitude and longitude must be specified")
    }
    # Grouped data: run the calculation once per group. .keep = TRUE leaves the
    # grouping columns in each piece so they can be used as latitude/longitude.
    if (dplyr::is_grouped_df(data)) {
        return(dplyr::group_modify(data, function(df, key) {
            minimum_temperature_internal(df, timestamp = !!ts_quo,
                                temperature = !!temp_quo,
                                latitude = !!lat_quo, longitude = !!lon_quo,
                                max_lag = max_lag, max_gap = max_gap, ...)
        }, .keep = TRUE))
    }

    pick <- function(quo, name) {
        loc <- tidyselect::eval_select(quo, data)
        if (length(loc) != 1L) {
            stop(name, " must select exactly one column")
        }
        data[[loc]]
    }
    times <- pick(ts_quo, "timestamp")
    temp <- pick(temp_quo, "temperature")

    # Latitude/longitude are evaluated with the data as mask, so they can be a
    # column name or a plain number, but must resolve to a single value.
    single_value <- function(quo, name) {
        if (rlang::quo_is_null(quo)) {
            return(NULL)
        }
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
    latitude <- single_value(lat_quo, "latitude")
    longitude <- single_value(lon_quo, "longitude")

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
    solar_times <- as.POSIXct(as.numeric(times), origin = "1970-01-01", tz = "UTC")
    shifted <- center_time(solar_times, as = 12, to = "set",
                           latitude = latitude, longitude = longitude, ...)
    tz <- "UTC"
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
