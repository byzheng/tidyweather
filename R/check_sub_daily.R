#' Validate sub-daily weather records
#'
#' Check timestamps and temperatures together or independently. Timestamp
#' checks detect duplicates and unexpected sampling intervals. Temperature
#' checks detect missing values, extremes, rapid changes, and optionally
#' daily minima away from sunrise. Records are not changed or filled.
#' Temperature-only checks require timestamps but do not report timestamp
#' duplicates or unexpected intervals; use the timestamp check for those.
#'
#' Timestamps are sorted for checking, and intervals are measured in elapsed
#' seconds. The timestamp check counts all rows at duplicated timestamps.
#' A single observation has no intervals to check.
#' Grouped data frames are checked separately within each non-empty group.
#' Diagnostics identify the groups with issues; the same timestamp may appear
#' in different groups.
#'
#' The optional sunrise check uses [minimum_temperature()] to group observations
#' around conventional sunrise and select the earliest tied minimum. It compares each
#' complete day's minimum with that day's calculated sunrise to detect
#' a possible time-zone mismatch. At least three complete days are needed;
#' otherwise a warning is issued and the sunrise check is skipped. Incomplete
#' days are omitted with warnings from [minimum_temperature()]. Errors from
#' [sun_rise_set()], such as polar day or night, are propagated.
#'
#' @param data A non-empty data frame containing timestamps and, except for
#'   timestamp-only checks, temperatures.
#' @param timestamp,temperature <[`tidy-select`][dplyr::dplyr_tidy_select]>
#'   Columns containing `POSIXct` timestamps and numeric temperatures,
#'   respectively. Each selection must identify exactly one column. Defaults
#'   to columns named `timestamp` and `temperature`.
#' @param sampling_interval Inclusive minimum and maximum intervals in seconds,
#'   defaulting to `c(600, 1200)` (10 to 20 minutes). Both bounds must be
#'   positive and less than one day. A single number specifies an exact
#'   interval.
#' @param temperature_range Ordered, finite, inclusive numeric bounds for
#'   temperature. Defaults to `weather_options$get("quality.temperature.range")`.
#'   If `NULL`, no range check is performed.
#' @param slope_limit,curvature_limit Optional non-negative limits in degrees
#'   Celsius per hour. Slope is the temperature change per hour; curvature is
#'   the difference between consecutive slopes, not a second derivative.
#'   Its value depends on the sampling interval. Only consecutive, non-missing
#'   observations within the accepted interval are used. Observations at duplicate timestamps
#'   are excluded from these checks. The defaults are
#'   `weather_options$get("quality.temperature.slope_limit")` and
#'   `weather_options$get("quality.temperature.curvature_limit")`, respectively.
#'   If a limit is `NULL`, that check is skipped.
#' @param latitude,longitude Optional site coordinates, as numeric values or
#'   expressions evaluated in `data`, such as column names. Each must contain
#'   exactly one unique finite value per group. Use `.env` to refer explicitly
#'   to a value outside `data` when a column has the same name. If both are
#'   supplied, daily temperature minima are compared with conventional sunrise
#'   (sun 0.833 degrees below the horizon). This
#'   check is meaningful only for suitably complete temperature records and
#'   cannot establish the correct time zone on its own.
#' @param sunrise_tolerance Maximum difference in seconds between a daily
#'   minimum and sunrise; defaults to 10800 (3 hours).
#' @param sunrise_bad_fraction Maximum fraction of complete days whose minima
#'   may be farther from sunrise than `sunrise_tolerance`. If the
#'   fraction exceeds this value, a possible time-zone mismatch is reported.
#'   Defaults to 0.5. The upper `sampling_interval` bound is used as the
#'   maximum permitted gap when checking coverage in the shifted time frame;
#'   allow for small shifts in intervals when choosing that bound.
#' @return The `check_` functions return `TRUE` when valid, otherwise a single
#'   diagnostic string. The `assert_` functions return `data` invisibly when
#'   valid and stop with an error otherwise. Invalid configuration or column
#'   selections raise errors in both forms.
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:3 * 900
#' weather <- data.frame(timestamp = times, temperature = c(12, 13, 14, 15))
#' check_sub_daily(weather, temperature_range = c(-50, 60))
#' check_sub_daily_times(weather["timestamp"])
#' check_sub_daily_temperature(weather, temperature_range = c(-50, 60))
#' weather |> assert_sub_daily() |> nrow()
#'
#' # Select differently named columns and validate them in a pipeline.
#' observations <- data.frame(observed_at = times, air_temp = c(12, 13, 14, 15))
#' observations |>
#'   assert_sub_daily_times(timestamp = observed_at) |>
#'   assert_sub_daily_temperature(timestamp = observed_at, temperature = air_temp,
#'                                temperature_range = c(-50, 60))
#'
#' # Use a different pair of coordinates for each site.
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:(5 * 96 - 1) * 900
#' dates <- as.Date(format(times, "%Y-%m-%d", tz = "Australia/Brisbane"))
#' dawn_a <- sun_rise_set(dates, -27.5, 153, timezone = "Australia/Brisbane", angle = 0.833)
#' dawn_b <- sun_rise_set(dates, 0, 100, timezone = "Australia/Brisbane", angle = 0.833)
#' sites <- data.frame(
#'   site = rep(c("a", "b"), each = length(times)),
#'   timestamp = rep(times, 2),
#'   temperature = c(15 + abs(as.numeric(times) - as.numeric(dawn_a)) / 3600,
#'                   15 + abs(as.numeric(times) - as.numeric(dawn_b)) / 3600),
#'   site_latitude = rep(c(-27.5, 0), each = length(times)),
#'   site_longitude = rep(c(153, 100), each = length(times))
#' )
#' sites |>
#'   dplyr::group_by(site) |>
#'   assert_sub_daily(latitude = site_latitude, longitude = site_longitude,
#'                    slope_limit = NULL, curvature_limit = NULL)
#'
#' # Invalid data return a diagnostic string from the check function.
#' observations$air_temp[2] <- NA
#' check_sub_daily_temperature(observations, timestamp = observed_at,
#'                             temperature = air_temp)
#' @export
check_sub_daily <- function(
    data, timestamp = "timestamp", temperature = "temperature",
    sampling_interval = c(600, 1200),
    temperature_range = weather_options$get("quality.temperature.range"),
    slope_limit = weather_options$get("quality.temperature.slope_limit"),
    curvature_limit = weather_options$get("quality.temperature.curvature_limit"),
    latitude = NULL, longitude = NULL,
    sunrise_tolerance = 10800, sunrise_bad_fraction = 0.5
) {
    sub_daily_check_groups(
        data, rlang::enquo(timestamp), rlang::enquo(temperature), sampling_interval,
        check_times = TRUE, temperature_range = temperature_range,
        slope_limit = slope_limit, curvature_limit = curvature_limit,
        latitude = rlang::enquo(latitude), longitude = rlang::enquo(longitude),
        sunrise_tolerance = sunrise_tolerance, sunrise_bad_fraction = sunrise_bad_fraction
    )
}

#' @rdname check_sub_daily
#' @export
assert_sub_daily <- function(
    data, timestamp = "timestamp", temperature = "temperature",
    sampling_interval = c(600, 1200),
    temperature_range = weather_options$get("quality.temperature.range"),
    slope_limit = weather_options$get("quality.temperature.slope_limit"),
    curvature_limit = weather_options$get("quality.temperature.curvature_limit"),
    latitude = NULL, longitude = NULL,
    sunrise_tolerance = 10800, sunrise_bad_fraction = 0.5
) {
    result <- check_sub_daily(
        data, timestamp = {{ timestamp }}, temperature = {{ temperature }},
        sampling_interval = sampling_interval, temperature_range = temperature_range,
        slope_limit = slope_limit, curvature_limit = curvature_limit,
        latitude = {{ latitude }}, longitude = {{ longitude }},
        sunrise_tolerance = sunrise_tolerance, sunrise_bad_fraction = sunrise_bad_fraction
    )
    if (!isTRUE(result)) {
        stop("Assertion on sub-daily weather data failed: ", result, call. = FALSE)
    }
    invisible(data)
}

#' @rdname check_sub_daily
#' @export
check_sub_daily_times <- function(
    data, timestamp = "timestamp", sampling_interval = c(600, 1200)
) {
    sub_daily_check_groups(
        data, rlang::enquo(timestamp), NULL, sampling_interval, check_times = TRUE
    )
}

#' @rdname check_sub_daily
#' @export
assert_sub_daily_times <- function(
    data, timestamp = "timestamp", sampling_interval = c(600, 1200)
) {
    result <- check_sub_daily_times(
        data, timestamp = {{ timestamp }}, sampling_interval = sampling_interval
    )
    if (!isTRUE(result)) {
        stop("Assertion on sub-daily timestamps failed: ", result, call. = FALSE)
    }
    invisible(data)
}

#' @rdname check_sub_daily
#' @export
check_sub_daily_temperature <- function(
    data, timestamp = "timestamp", temperature = "temperature",
    sampling_interval = c(600, 1200),
    temperature_range = weather_options$get("quality.temperature.range"),
    slope_limit = weather_options$get("quality.temperature.slope_limit"),
    curvature_limit = weather_options$get("quality.temperature.curvature_limit"),
    latitude = NULL, longitude = NULL, sunrise_tolerance = 10800,
    sunrise_bad_fraction = 0.5
) {
    sub_daily_check_groups(
        data, rlang::enquo(timestamp), rlang::enquo(temperature), sampling_interval,
        check_times = FALSE, temperature_range = temperature_range,
        slope_limit = slope_limit, curvature_limit = curvature_limit,
        latitude = rlang::enquo(latitude), longitude = rlang::enquo(longitude),
        sunrise_tolerance = sunrise_tolerance, sunrise_bad_fraction = sunrise_bad_fraction
    )
}

#' @rdname check_sub_daily
#' @export
assert_sub_daily_temperature <- function(
    data, timestamp = "timestamp", temperature = "temperature",
    sampling_interval = c(600, 1200),
    temperature_range = weather_options$get("quality.temperature.range"),
    slope_limit = weather_options$get("quality.temperature.slope_limit"),
    curvature_limit = weather_options$get("quality.temperature.curvature_limit"),
    latitude = NULL, longitude = NULL, sunrise_tolerance = 10800,
    sunrise_bad_fraction = 0.5
) {
    result <- check_sub_daily_temperature(
        data, timestamp = {{ timestamp }}, temperature = {{ temperature }},
        sampling_interval = sampling_interval, temperature_range = temperature_range,
        slope_limit = slope_limit, curvature_limit = curvature_limit,
        latitude = {{ latitude }}, longitude = {{ longitude }},
        sunrise_tolerance = sunrise_tolerance, sunrise_bad_fraction = sunrise_bad_fraction
    )
    if (!isTRUE(result)) {
        stop("Assertion on sub-daily temperatures failed: ", result, call. = FALSE)
    }
    invisible(data)
}

sub_daily_check_groups <- function(
    data, timestamp, temperature, sampling_interval, check_times,
    temperature_range = NULL, slope_limit = NULL, curvature_limit = NULL,
    latitude = NULL, longitude = NULL, sunrise_tolerance = 10800,
    sunrise_bad_fraction = 0.5
) {
    grouped <- dplyr::is_grouped_df(data) && nrow(data) > 0L
    if (grouped) {
        rows <- dplyr::group_rows(data)
        keys <- dplyr::group_keys(data)
        data <- dplyr::ungroup(data)
    } else {
        rows <- list(NULL)
    }
    issues <- character()
    for (i in seq_along(rows)) {
        if (grouped && !length(rows[[i]])) next
        group_data <- if (grouped) data[rows[[i]], , drop = FALSE] else data
        context <- sub_daily_context(group_data, timestamp, temperature, sampling_interval)
        if (is.character(context)) {
            group_issues <- context
        } else {
            group_issues <- character()
            if (check_times) {
                group_issues <- sub_daily_times_issues(context$times, context$sampling_interval)
            }
            if (!is.null(temperature)) {
                group_issues <- c(group_issues, sub_daily_temperature_issues(
                    group_data, context$temperature, context$times, context$order,
                    context$sampling_interval, temperature_range, slope_limit,
                    curvature_limit, context$timezone,
                    rlang::eval_tidy(latitude, data = group_data),
                    rlang::eval_tidy(longitude, data = group_data), sunrise_tolerance,
                    sunrise_bad_fraction
                ))
            }
        }
        if (length(group_issues)) {
            result <- paste(group_issues, collapse = "; ")
            if (grouped) {
                labels <- vapply(keys, function(key) {
                    paste(format(key[i]), collapse = ", ")
                }, character(1))
                group <- paste(paste0(names(keys), " = ", labels), collapse = ", ")
                result <- paste0(group, ": ", result)
            }
            issues <- c(issues, result)
        }
    }
    if (length(issues)) paste(issues, collapse = "; ") else TRUE
}

sub_daily_context <- function(data, timestamp, temperature, sampling_interval) {
    if (!is.data.frame(data) || nrow(data) == 0L) {
        return("data must be a non-empty data frame")
    }
    time_column <- tidyselect::eval_select(timestamp, data, allow_rename = FALSE)
    if (length(time_column) != 1L) {
        stop("timestamp must select exactly one column")
    }
    temp_column <- NULL
    if (!is.null(temperature)) {
        temp_column <- tidyselect::eval_select(temperature, data, allow_rename = FALSE)
        if (length(temp_column) != 1L || unname(time_column) == unname(temp_column)) {
            stop("timestamp and temperature must each select a different column")
        }
    }
    times <- data[[unname(time_column)]]
    if (!inherits(times, "POSIXct") || anyNA(times) ||
        any(!is.finite(as.numeric(times)))) {
        return("timestamp must contain non-missing, finite POSIXct values")
    }
    if (!is.numeric(sampling_interval) || !length(sampling_interval) ||
        length(sampling_interval) > 2L || any(!is.finite(sampling_interval)) ||
        any(sampling_interval <= 0 | sampling_interval >= 86400) ||
        (length(sampling_interval) == 2L && sampling_interval[1] > sampling_interval[2])) {
        stop("sampling_interval must contain one interval or two ordered bounds in seconds, greater than zero and less than one day")
    }
    if (length(sampling_interval) == 1L) {
        sampling_interval <- rep(sampling_interval, 2L)
    }
    timezone <- attr(times, "tzone")
    if (is.null(timezone) || identical(timezone, "")) {
        message("No time zone specified, using system time zone.")
        timezone <- Sys.timezone()
    }
    if (!is.character(timezone) || length(timezone) != 1L ||
        is.na(timezone) || !timezone %in% OlsonNames()) {
        return("timestamp must have a valid Olson time zone")
    }
    order_time <- order(times)
    list(times = times[order_time], order = order_time, timezone = timezone,
        temperature = names(temp_column), sampling_interval = sampling_interval)
}

sub_daily_times_issues <- function(times, sampling_interval) {
    seconds <- as.numeric(times)
    # Check duplicate timestamps and intervals between distinct observations.
    duplicated_time <- duplicated(seconds) | duplicated(seconds, fromLast = TRUE)
    intervals <- diff(seconds[!duplicated(seconds)])
    bad_interval <- intervals < sampling_interval[1] - 1e-7 |
        intervals > sampling_interval[2] + 1e-7
    issues <- character()
    if (any(duplicated_time)) {
        issues <- c(issues, paste0(sum(duplicated_time), " rows with duplicate timestamps"))
    }
    if (any(bad_interval)) {
        issues <- c(issues, paste0(sum(bad_interval), " unexpected sampling intervals"))
    }
    issues
}

sub_daily_temperature_issues <- function(
    data, column, times, order_time,
    sampling_interval, temperature_range,
    slope_limit, curvature_limit, timezone,
    latitude, longitude, sunrise_tolerance, sunrise_bad_fraction
) {
    values <- data[[column]]
    if (!is.numeric(values) || !is.null(dim(values))) {
        return("temperature must be a numeric column")
    }
    if (any(!is.finite(values) & !is.na(values))) {
        return("non-missing temperatures must be finite")
    }
    if (!is.null(temperature_range) &&
        (!is.numeric(temperature_range) || length(temperature_range) != 2L ||
         any(!is.finite(temperature_range)) || temperature_range[1] > temperature_range[2])) {
        stop("temperature_range must contain two finite, ordered numeric bounds")
    }
    for (limit in list(slope_limit = slope_limit, curvature_limit = curvature_limit,
                       sunrise_tolerance = sunrise_tolerance)) {
        if (!is.null(limit) && (!is.numeric(limit) || length(limit) != 1L ||
            !is.finite(limit) || limit < 0)) {
            stop("limits and sunrise_tolerance must be single non-negative finite numbers")
        }
    }
    if (is.null(sunrise_tolerance)) {
        stop("sunrise_tolerance must be a single non-negative finite number")
    }
    if (!is.numeric(sunrise_bad_fraction) || length(sunrise_bad_fraction) != 1L ||
        !is.finite(sunrise_bad_fraction) || sunrise_bad_fraction < 0 ||
        sunrise_bad_fraction > 1) {
        stop("sunrise_bad_fraction must be a single finite number in [0, 1]")
    }
    if (xor(is.null(latitude), is.null(longitude))) {
        stop("latitude and longitude must be supplied together")
    }
    if (!is.null(latitude)) {
        latitude <- validate_latitude(latitude)
        longitude <- validate_longitude(longitude)
    }
    values <- values[order_time]
    issues <- character()
    missing <- check_missing_values(data, column)
    if (!is.null(missing)) {
        issues <- c(issues, paste0(missing$n_missing, " missing temperature values"))
    }
    # Check the lower and upper boundary.
    if (!is.null(temperature_range)) {
        extreme <- !is.na(values) &
            (values < temperature_range[1] | values > temperature_range[2])
        if (any(extreme)) {
            issues <- c(issues, paste0(sum(extreme), " temperatures outside the allowed range"))
        }
    }
    if (!is.null(slope_limit) || !is.null(curvature_limit)) {
        # Calculate the slope and curvature from consecutive observations.
        seconds <- as.numeric(times)
        duplicated_time <- duplicated(seconds) | duplicated(seconds, fromLast = TRUE)
        intervals <- diff(seconds)
        valid_pair <- c(FALSE, intervals >= sampling_interval[1] - 1e-7 &
                                intervals <= sampling_interval[2] + 1e-7) &
            !duplicated_time & !c(FALSE, utils::head(duplicated_time, -1)) &
            !is.na(values) & !c(TRUE, utils::head(is.na(values), -1))
        slope <- c(NA_real_, diff(values) / diff(seconds) * 3600)
        slope[!valid_pair] <- NA_real_
        curvature <- c(NA_real_, diff(slope))
        if (!is.null(slope_limit) && any(abs(slope) > slope_limit, na.rm = TRUE)) {
            issues <- c(issues, paste0(sum(abs(slope) > slope_limit, na.rm = TRUE),
                                       " temperature slopes exceed the limit"))
        }
        if (!is.null(curvature_limit) && any(abs(curvature) > curvature_limit, na.rm = TRUE)) {
            issues <- c(issues, paste0(sum(abs(curvature) > curvature_limit, na.rm = TRUE),
                                       " temperature curvatures exceed the limit"))
        }
    }
    if (!is.null(latitude)) {
        issues <- c(issues, check_sub_daily_sunrise(times, values, timezone,
                                                   latitude, longitude,
                                                   sunrise_tolerance,
                                                   sunrise_bad_fraction,
                                                   sampling_interval[2]))
    }
    issues
}

check_sub_daily_sunrise <- function(
    times, values, timezone, latitude, longitude,
    sunrise_tolerance, sunrise_bad_fraction, max_gap
) {
    if (!any(!is.na(values))) {
        warning("Not enough complete days to check sunrise", call. = FALSE)
        return(character())
    }
    minima <- minimum_temperature_internal(
        data.frame(timestamp = times, temperature = values),
        "timestamp", "temperature",
        latitude = latitude, longitude = longitude, angle = 0.833,
        max_gap = max_gap, max_lag = Inf
    )
    if (nrow(minima) < 3L) {
        warning("Not enough complete days to check sunrise", call. = FALSE)
        return(character())
    }
    minimum_dates <- as.Date(format(minima$timestamp, "%Y-%m-%d", tz = timezone))
    dawn <- sun_rise_set(minimum_dates, latitude, longitude, timezone = timezone,
                        angle = 0.833, flag = "rise")
    bad_fraction <- mean(abs(as.numeric(minima$timestamp) - as.numeric(dawn)) >
                            sunrise_tolerance)
    if (bad_fraction > sunrise_bad_fraction) {
        paste0(round(bad_fraction * 100, 1),
            "% daily temperature minima away from sunrise; possible time-zone mismatch")
    } else character()
}
