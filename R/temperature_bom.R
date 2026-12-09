#' Daily extreme temperature following the BoM 9 am convention
#'
#' Shared implementation of [minimum_temperature_bom()] and
#' [maximum_temperature_bom()].
#'
#' Each window runs from 9 am to the next 9 am in local standard time without
#' daylight saving (see [oz_standard_utc_offset()]). Windows are calculated from
#' the UTC instant of each timestamp, so the result does not depend on the
#' time zone attribute of the timestamps. A window labelled with its starting
#' date `D` covers 9 am on `D` to 9 am on `D + 1`. The maximum keeps the label
#' `D` (the day it normally occurs), the minimum is labelled `D + 1` (the
#' morning of the 9 am reading).
#'
#' Note: the window is half-open, so an observation at exactly 09:00 starts the
#' next window. A fixed window can also pick an extreme from the wrong day. For
#' example, a warm morning before 9 am on `D + 1` that is hotter than the
#' afternoon of `D` becomes the maximum labelled `D`. It is not corrected.
#' BoM's treatment of an observation at exactly 09:00 has not been verified.
#'
#' @param extreme `"min"` or `"max"`.
#' @noRd
bom_daily_extreme <- function(
    data, ts_quo, temp_quo, lat_quo, lon_quo,
    max_gap, extreme = c("min", "max")
) {
    extreme <- match.arg(extreme)
    if (!is.data.frame(data) || nrow(data) < 1) {
        stop("data must be a non-empty data frame")
    }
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
            bom_daily_extreme(df, ts_quo, temp_quo, lat_quo, lon_quo,
                            max_gap, extreme)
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

    # Coordinates are evaluated with the data as mask, so they can be a column
    # name or a plain number, but must resolve to a single value.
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
    latitude <- validate_latitude(single_value(lat_quo, "latitude"))
    longitude <- validate_longitude(single_value(lon_quo, "longitude"))

    if (!inherits(times, "POSIXct")) {
        stop("timestamp must be a POSIXct column")
    }
    if (!is.numeric(temp)) {
        stop("temperature must be a numeric column")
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

    # Seconds in local standard time (no daylight saving), counted from the
    # epoch; the 9 am start of window `d` is d * 86400 + 9 * 3600.
    offset <- oz_standard_utc_offset(latitude, longitude)
    # as.numeric(times) is the number of seconds since the epoch in UTC
    # offset is the local standard time offset in hours
    local <- as.numeric(times) + offset * 3600
    window <- floor((local - 9 * 3600) / 86400)
    windows <- seq(min(window), max(window))
    starts <- windows * 86400 + 9 * 3600

    usable <- !is.na(temp)
    observations <- split(local[usable],
                          factor(window[usable], levels = windows))
    complete <- vapply(seq_along(windows), function(i) {
        values <- sort(observations[[i]])
        length(values) > 0L &&
            all(diff(c(starts[i], values, starts[i] + 86400)) <= max_gap)
    }, logical(1))
    if (any(!complete)) {
        warning("incomplete 9 am windows omitted (window start dates): ",
                paste(format(as.Date(windows[!complete], origin = "1970-01-01")),
                    collapse = ", "),
                call. = FALSE)
    }

    # Order by temperature then time so the earliest tie is first.
    eligible <- which(usable & complete[match(window, windows)])
    sign <- if (extreme == "min") 1 else -1
    ord <- eligible[order(window[eligible], sign * temp[eligible],
                        local[eligible])]
    idx <- ord[!duplicated(window[ord])]

    start_date <- as.Date(window[idx], origin = "1970-01-01")
    tibble::tibble(
        date = if (extreme == "min") start_date + 1 else start_date,
        temperature = temp[idx],
        timestamp = times[idx]
    )
}

#' Daily minimum temperature from sub-daily records (BoM convention)
#'
#' Calculate daily minimum temperatures with the Bureau of Meteorology (BoM)
#' convention also used by SILO: the minimum of the 24 hours from 9 am on the
#' previous day to 9 am on the day, in local standard time without daylight
#' saving. The minimum is assigned to the day of the 9 am reading.
#'
#' The local standard time is derived from the coordinates with
#' [oz_standard_utc_offset()], so the site must be in Australia. The calculation
#' uses the instant of each timestamp, so it does not depend on the time zone
#' attribute of `timestamp`; it assumes the instants are correct.
#'
#' @section Observation windows:
#' For a window from 9 am on day D to 9 am on day D + 1, the minimum is
#' labelled D + 1 and the maximum is labelled D. Thus, the minimum and maximum
#' labelled with the same date come from different windows.
#'
#' The extreme is determined from all usable observations in the window,
#' regardless of when it occurs. For example, a temperature before 9 am on
#' D + 1 may be the maximum labelled D, even if it is warmer than the
#' preceding afternoon. No correction is applied.
#'
#' This implementation includes the 9 am observation at the start of the
#' window and excludes the one at its end. BoM's exact treatment of an
#' observation at 9 am has not been verified. Values are calculated from the
#' supplied observations and can differ from BoM's measured extrema when
#' sampling intervals miss a peak or trough. BoM notes that historical
#' observation practices, including the use of daylight saving, have varied.
#'
#' A window is complete when usable observations cover it with no gap longer
#' than `max_gap`, including the gaps between the window boundaries and the
#' nearest observations. This checks sampling coverage, not whether an
#' unobserved temperature was lower. Incomplete windows are omitted with a
#' warning.
#'
#' @param data A non-empty data frame containing timestamps and temperatures.
#'   For a grouped data frame (see [dplyr::group_by()]) the calculation is done
#'   separately for each group and the grouping columns are kept in the result.
#' @param timestamp,temperature <[`tidy-select`][dplyr::dplyr_tidy_select]>
#'   Required. Columns containing `POSIXct` timestamps and numeric
#'   temperatures. Each must identify exactly one column.
#' @param latitude,longitude Required site coordinates in degrees, given as a
#'   column name or a number. Each must resolve to one finite value per group.
#'   They define the local standard time.
#' @param max_gap Maximum gap in seconds between usable observations or
#'   between a window boundary and its nearest observation. Defaults to 1200
#'   seconds (20 minutes). Use a value appropriate for the sampling interval,
#'   for example 3600 for hourly data.
#'
#' @return A tibble with one row per complete window: `date` (the day of the
#'   9 am reading at the end of the window), `temperature` (minimum) and
#'   `timestamp` (original timestamp of the minimum). Ties use the earliest
#'   timestamp. Missing temperatures are not usable observations; missing
#'   timestamps are ignored.
#' @references Bureau of Meteorology,
#'   \url{https://www.bom.gov.au/climate/cdo/about/about-airtemp-data.shtml}
#'   (About Air Temperature Data).
#' @seealso [maximum_temperature_bom()], [minimum_temperature()]
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
#' weather <- data.frame(timestamp = times,
#'                       temperature = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24))
#' minimum_temperature_bom(weather, timestamp, temperature,
#'                         latitude = -27.5, longitude = 153, max_gap = 3600)
#' @export
minimum_temperature_bom <- function(data, timestamp, temperature,
                                    latitude, longitude, max_gap = 1200) {
    bom_daily_extreme(data, rlang::enquo(timestamp), rlang::enquo(temperature),
                      rlang::enquo(latitude), rlang::enquo(longitude),
                      max_gap, "min")
}

#' Daily maximum temperature from sub-daily records (BoM convention)
#'
#' Calculate daily maximum temperatures with the Bureau of Meteorology (BoM)
#' convention also used by SILO: the maximum of the 24 hours from 9 am to the
#' next 9 am in local standard time without daylight saving. The maximum is
#' assigned to the day before the 9 am reading, which is the day it normally
#' occurs.
#'
#' See [minimum_temperature_bom()] for how the local standard time and window
#' completeness are determined.
#'
#' @inheritSection minimum_temperature_bom Observation windows
#' @inheritParams minimum_temperature_bom
#' @return A tibble with one row per complete window: `date` (the day on which
#'   the window starts at 9 am), `temperature` (maximum) and `timestamp`
#'   (original timestamp of the maximum). Ties use the earliest timestamp.
#' @references Bureau of Meteorology,
#'   \url{https://www.bom.gov.au/climate/cdo/about/about-airtemp-data.shtml}
#'   (About Air Temperature Data).
#' @seealso [minimum_temperature_bom()], [maximum_temperature()]
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
#' weather <- data.frame(timestamp = times,
#'                       temperature = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24))
#' maximum_temperature_bom(weather, timestamp, temperature,
#'                         latitude = -27.5, longitude = 153, max_gap = 3600)
#' @export
maximum_temperature_bom <- function(data, timestamp, temperature,
                                    latitude, longitude, max_gap = 1200) {
    bom_daily_extreme(data, rlang::enquo(timestamp), rlang::enquo(temperature),
                      rlang::enquo(latitude), rlang::enquo(longitude),
                      max_gap, "max")
}
