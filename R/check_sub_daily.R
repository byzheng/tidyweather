#' Check sub-daily weather records for data quality issues
#'
#' Check timestamp continuity, duplicate timestamps, missing values, and
#' optionally variable-specific ranges and rates of change. Observations are
#' reported, not removed, changed, or filled.
#'
#' @param data A non-empty data frame containing a `POSIXct` `timestamp`
#'   column and numeric weather columns. Timestamps must not be missing.
#' @param key_cols Character vector of weather column names to check.
#' @param sampling_interval Expected interval between observations in seconds.
#'   Defaults to 900 (15 minutes).
#' @param ranges Named list of inclusive numeric bounds, such as
#'   `list(temperature = c(-50, 60), humidity = c(0, 100))`. Only the
#'   specified columns are checked.
#' @param slope_limits,curvature_limits Optional named numeric vectors of
#'   non-negative limits for each column. Slope is the change in value per
#'   second; curvature is the difference between consecutive slopes. Only
#'   consecutive, non-missing observations at the expected interval are used.
#'   Observations at duplicate timestamps are excluded from these checks.
#' @param temperature_col Optional name of a temperature column in `key_cols`.
#'   When supplied with `latitude` and `longitude`, daily minima are compared
#'   with nautical dawn. This check is meaningful only for suitably complete
#'   temperature records.
#' @param latitude,longitude Site coordinates for the optional dawn check.
#' @param sunrise_tolerance Maximum difference in seconds between a daily
#'   minimum and nautical dawn; defaults to 10800 (3 hours).
#' @param stop_on_error If `TRUE`, stop when any quality issue is found.
#' @return A list with `is_valid`, `time_gaps` (all unexpected intervals),
#'   `duplicate_timestamps`, `missing_values`, `extreme_values`,
#'   `rapid_changes`, and `sunrise_issues`. Components with no issues are
#'   `NULL`. Times retain the input time zone.
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:3 * 900
#' weather <- data.frame(timestamp = times, temperature = c(12, 13, 14, 15),
#'                       humidity = c(80, 78, 76, 74))
#' check_sub_daily(weather, key_cols = c("temperature", "humidity"),
#'                 ranges = list(humidity = c(0, 100)))
#' @export
check_sub_daily <- function(
    data, key_cols, sampling_interval = 900,
    ranges = list(), slope_limits = NULL,
    curvature_limits = NULL, temperature_col = NULL,
    latitude = NULL, longitude = NULL,
    sunrise_tolerance = 10800, stop_on_error = FALSE
) {
    if (!is.data.frame(data) || nrow(data) == 0) {
        stop("data must be a non-empty data frame")
    }
    if (!"timestamp" %in% names(data) || !inherits(data$timestamp, "POSIXct") ||
        anyNA(data$timestamp) || any(!is.finite(as.numeric(data$timestamp)))) {
        stop("timestamp must be a non-missing, finite POSIXct column")
    }
    if (!is.character(key_cols) || !length(key_cols) || anyNA(key_cols) ||
        any(!nzchar(key_cols)) || anyDuplicated(key_cols) ||
        "timestamp" %in% key_cols) {
        stop("key_cols must contain unique weather column names")
    }
    missing_cols <- setdiff(key_cols, names(data))
    if (length(missing_cols)) {
        stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
    }
    if (any(!vapply(data[key_cols], is.numeric, logical(1)))) {
        stop("weather columns in key_cols must be numeric")
    }
    if (any(vapply(data[key_cols], function(x) any(!is.finite(x) & !is.na(x)),
                   logical(1)))) {
        stop("non-missing weather values must be finite")
    }
    if (!is.numeric(sampling_interval) || length(sampling_interval) != 1L ||
        !is.finite(sampling_interval) || sampling_interval <= 0 ||
        sampling_interval >= 86400) {
        stop("sampling_interval must be a positive number of seconds less than one day")
    }
    if (!is.logical(stop_on_error) || length(stop_on_error) != 1L ||
        is.na(stop_on_error)) {
        stop("stop_on_error must be TRUE or FALSE")
    }
    if (!is.list(ranges)) {
        stop("ranges must be a named list")
    }
    check_names <- function(x, arg) {
        if (length(x) && (is.null(names(x)) || anyNA(names(x)) ||
            any(!nzchar(names(x))) || anyDuplicated(names(x)) ||
            any(!names(x) %in% key_cols))) {
            stop(arg, " must have unique names from key_cols")
        }
    }
    check_names(ranges, "ranges")
    for (bounds in ranges) {
        if (!is.numeric(bounds) || length(bounds) != 2L ||
            any(!is.finite(bounds)) || bounds[1] > bounds[2]) {
            stop("each range must contain two finite, ordered numeric bounds")
        }
    }
    for (arg in c("slope_limits", "curvature_limits")) {
        limits <- get(arg)
        if (!is.null(limits) && (!is.numeric(limits) ||
            any(!is.finite(limits)) || any(limits < 0))) {
            stop(arg, " must be a named numeric vector of non-negative limits")
        }
        check_names(limits, arg)
    }
    if (!is.numeric(sunrise_tolerance) || length(sunrise_tolerance) != 1L ||
        !is.finite(sunrise_tolerance) || sunrise_tolerance < 0) {
        stop("sunrise_tolerance must be a non-negative number of seconds")
    }
    if (is.null(temperature_col)) {
        if (!is.null(latitude) || !is.null(longitude)) {
            stop("temperature_col, latitude and longitude must be supplied together")
        }
    } else {
        if (!is.character(temperature_col) || length(temperature_col) != 1L ||
            is.na(temperature_col) || !temperature_col %in% key_cols ||
            is.null(latitude) || is.null(longitude)) {
            stop("temperature_col must be in key_cols and supplied with latitude and longitude")
        }
        latitude <- validate_latitude(latitude)
        longitude <- validate_longitude(longitude)
    }

    timezone <- attr(data$timestamp, "tzone")
    if (is.null(timezone) || identical(timezone, "")) {
        timezone <- Sys.timezone()
    }
    if (!is.character(timezone) || length(timezone) != 1L ||
        is.na(timezone) || !timezone %in% OlsonNames()) {
        stop("timestamp must have a valid Olson time zone")
    }
    data <- data[order(data$timestamp), , drop = FALSE]
    timestamp <- data$timestamp
    seconds <- as.numeric(timestamp)

    # Check duplicate timestamps and intervals between distinct observations.
    duplicated_time <- duplicated(seconds) | duplicated(seconds, fromLast = TRUE)
    duplicate_timestamps <- if (any(duplicated_time)) {
        data[duplicated_time, , drop = FALSE]
    } else NULL
    unique_time <- timestamp[!duplicated(seconds)]
    intervals <- diff(as.numeric(unique_time))
    bad_interval <- which(abs(intervals - sampling_interval) > 1e-7)
    time_gaps <- if (length(bad_interval)) {
        data.frame(start = unique_time[bad_interval],
                   end = unique_time[bad_interval + 1L],
                   interval_seconds = intervals[bad_interval])
    } else NULL

    missing_values <- check_missing_values(data, key_cols)

    # Check the lower and upper boundary for each specified variable.
    extreme_values <- lapply(names(ranges), function(column) {
        value <- data[[column]]
        index <- which(!is.na(value) &
                       (value < ranges[[column]][1] | value > ranges[[column]][2]))
        if (!length(index)) return(NULL)
        data.frame(timestamp = timestamp[index], column = column, value = value[index])
    })
    extreme_values <- do.call(rbind, extreme_values)

    # Calculate the slope and curvature from consecutive observations.
    rapid_changes <- list()
    for (column in union(names(slope_limits), names(curvature_limits))) {
        value <- data[[column]]
        valid_pair <- c(FALSE, diff(seconds) == sampling_interval) &
            !duplicated_time & !c(FALSE, head(duplicated_time, -1)) &
            !is.na(value) & !c(TRUE, head(is.na(value), -1))
        slope <- c(NA_real_, diff(value) / diff(seconds))
        slope[!valid_pair] <- NA_real_
        curvature <- c(NA_real_, diff(slope))
        for (metric in c("slope", "curvature")) {
            limit <- if (metric == "slope") slope_limits[column] else curvature_limits[column]
            if (!length(limit) || is.na(limit)) next
            measure <- if (metric == "slope") slope else curvature
            index <- which(!is.na(measure) & abs(measure) > limit)
            if (length(index)) {
                rapid_changes[[length(rapid_changes) + 1L]] <- data.frame(
                    timestamp = timestamp[index], column = column, metric = metric,
                    value = value[index], change = measure[index], limit = unname(limit))
            }
        }
    }
    rapid_changes <- do.call(rbind, rapid_changes)

    # Check whether daily minimum temperature is around nautical dawn.
    sunrise_issues <- NULL
    if (!is.null(temperature_col)) {
        dates <- as.Date(format(timestamp, "%Y-%m-%d", tz = timezone))
        valid_dates <- unique(dates[!is.na(data[[temperature_col]])])
        if (length(valid_dates)) {
            dawn <- sun_rise_set(valid_dates, latitude, longitude, timezone = timezone,
                                 angle = 12, flag = "rise")
            issues <- lapply(seq_along(valid_dates), function(i) {
                index <- which(dates == valid_dates[i] & !is.na(data[[temperature_col]]))
                index <- index[data[[temperature_col]][index] == min(data[[temperature_col]][index])]
                differences <- abs(seconds[index] - as.numeric(dawn[i]))
                closest <- which.min(differences)
                if (differences[closest] <= sunrise_tolerance) return(NULL)
                data.frame(date = valid_dates[i], timestamp = timestamp[index[closest]],
                           nautical_dawn = dawn[i], difference_seconds = differences[closest])
            })
            sunrise_issues <- do.call(rbind, issues)
        }
    }
    result <- list(is_valid = is.null(time_gaps) && is.null(duplicate_timestamps) &&
                       is.null(missing_values) && is.null(extreme_values) &&
                       is.null(rapid_changes) && is.null(sunrise_issues),
                   time_gaps = time_gaps, duplicate_timestamps = duplicate_timestamps,
                   missing_values = missing_values, extreme_values = extreme_values,
                   rapid_changes = rapid_changes, sunrise_issues = sunrise_issues)
    if (!result$is_valid && stop_on_error) {
        issues <- names(result)[-1L][!vapply(result[-1L], is.null, logical(1))]
        stop("Sub-daily weather data quality issues found: ", paste(issues, collapse = ", "))
    }
    result
}
