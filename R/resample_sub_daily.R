#' Adaptively resample irregular sub-daily records
#'
#' Reduces unnecessarily high-frequency observations while keeping
#' observations that already have an acceptable interval. Unlike conventional
#' resampling, no fixed clock windows, interpolation or regularisation are
#' used: observations are aggregated sequentially, based on the observed
#' intervals. No quality control or outlier detection is performed; use
#' [check_sub_daily()] separately.
#'
#' @section Algorithm:
#' Observations are sorted chronologically (within each group) and processed
#' sequentially, starting with the first observation as the current group.
#' For each following observation:
#'
#' 1. If the interval from the previous observation is `>= min_interval`,
#'    the current group is closed and a new group starts with this observation.
#' 2. Otherwise the observation is added to the current group, unless
#'    `target_interval` is given and adding it would make the group duration
#'    (last minus first timestamp) exceed `target_interval`. In that case the
#'    current group is closed and a new group starts.
#' 3. If `target_interval` is given and the group duration equals
#'    `target_interval` after adding the observation, the group is closed.
#'
#' The final group is closed at the end of the series. A closed group is
#' aggregated with `method` and is labelled with the timestamp of its last
#' observation. Groups with a single observation keep their original
#' timestamp and value.
#'
#' With `target_interval = NULL` there is no limit on the duration of a
#' group, so continuous high-frequency data collapse into a single record.
#'
#' @section Special cases:
#' * Duplicated timestamps have a zero interval (always `< min_interval`) and
#'   are therefore aggregated with their neighbours.
#' * Missing values are removed before applying `method`. If all values in a
#'   group are missing, the result is `NA` (not `NaN`).
#' * Missing or infinite timestamps are not allowed and give an error.
#' * Grouped data frames are processed independently for each group and the
#'   grouping columns are kept.
#'
#' @param data A data frame, optionally grouped (e.g. by station or sensor).
#' @param timestamp <[`tidy-select`][dplyr::dplyr_tidy_select]> Column with
#'   the date-times (`POSIXct`).
#' @param temperature <[`tidy-select`][dplyr::dplyr_tidy_select]> Column with the
#'   numeric values to aggregate.
#' @param min_interval Minimum acceptable interval between consecutive
#'   observations, in minutes. Default is 10.
#' @param target_interval Optional maximum duration of an aggregation group,
#'   in minutes. `NULL` (default) means no limit.
#' @param method Function used to aggregate the values of a group. It receives
#'   a numeric vector without missing values and must return a single number.
#'   Default is [mean()].
#' @param ... Additional arguments passed to `method`.
#' @param n If `TRUE`, add column `n` with the number of observations in each
#'   group.
#' @param duration If `TRUE`, add column `duration` with the duration of each
#'   group in minutes (last minus first timestamp).
#'
#' @return A tibble with the grouping columns, `timestamp`, `temperature` (keeping
#'   their original names) and optionally `n` and `duration`. Other columns
#'   are dropped.
#' @export
#'
#' @examples
#' t0 <- as.POSIXct("2021-06-21 10:00", tz = "Australia/Brisbane")
#' d <- data.frame(
#'     timestamp = t0 + 60 * c(0, 15, 16, 17, 30, 45),
#'     temperature = c(20, 20.5, 20.6, 20.4, 21, 21.5)
#' )
#' # 10:15-10:17 are aggregated into one record at 10:17
#' resample_sub_daily(d, timestamp, temperature, n = TRUE)
#'
#' # Limit the duration of groups for continuous high-frequency data
#' d <- data.frame(
#'     timestamp = t0 + 60 * 0:60,
#'     temperature = seq(20, 22, length.out = 61)
#' )
#' resample_sub_daily(d, timestamp, temperature, target_interval = 15, n = TRUE, duration = TRUE)
resample_sub_daily <- function(
    data,
    timestamp,
    temperature,
    min_interval = 10,
    target_interval = NULL,
    method = mean,
    ...,
    n = FALSE,
    duration = FALSE
) {
    if (!is.data.frame(data)) {
        stop("`data` must be a data frame.", call. = FALSE)
    }
    check_interval <- function(x, name) {
        if (!is.numeric(x) || length(x) != 1L || is.na(x) || x <= 0) {
            stop("`", name, "` must be a single positive number of minutes.",
                 call. = FALSE)
        }
    }
    check_interval(min_interval, "min_interval")
    if (!is.null(target_interval)) {
        check_interval(target_interval, "target_interval")
    }
    method <- match.fun(method)

    ts_quo <- rlang::enquo(timestamp)
    val_quo <- rlang::enquo(temperature)
    ts_name <- names(tidyselect::eval_select(ts_quo, data))
    val_name <- names(tidyselect::eval_select(val_quo, data))
    if (length(ts_name) != 1L || length(val_name) != 1L) {
        stop("`timestamp` and `temperature` must each select exactly one column.",
             call. = FALSE)
    }

    resample_one <- function(df) {
        resample_sub_daily_one(df, ts_name, val_name, min_interval * 60,
                               if (is.null(target_interval)) NULL else target_interval * 60,
                               method, list(...), n, duration)
    }

    if (dplyr::is_grouped_df(data)) {
        return(dplyr::group_modify(data, function(df, key) resample_one(df),
                                   .keep = TRUE))
    }
    resample_one(data)
}

# Resample one ungrouped data frame; intervals are in seconds.
resample_sub_daily_one <- function(df, ts_name, val_name, min_sec, target_sec,
                                   method, method_args, keep_n, keep_duration) {
    times <- df[[ts_name]]
    if (!inherits(times, "POSIXct")) {
        stop("`", ts_name, "` must be a POSIXct column.", call. = FALSE)
    }
    secs <- as.numeric(times)
    if (any(!is.finite(secs))) {
        stop("`", ts_name, "` must not contain missing or infinite values.",
             call. = FALSE)
    }
    values <- df[[val_name]]
    if (!is.numeric(values) && !is.logical(values)) {
        stop("`", val_name, "` must be numeric.", call. = FALSE)
    }

    # stable ordering keeps the original order of duplicated timestamps
    ord <- order(secs)
    secs <- secs[ord]
    values <- values[ord]
    n_obs <- length(secs)

    gid <- resample_group_id(secs, min_sec, target_sec)
    n_grp <- if (n_obs > 0L) gid[n_obs] else 0L
    first <- if (n_obs > 0L) which(c(TRUE, diff(gid) != 0L)) else integer()
    last <- if (n_obs > 0L) c(first[-1L] - 1L, n_obs) else integer()
    size <- last - first + 1L

    out_val <- values[last]
    multi <- which(size > 1L)
    for (g in multi) {
        x <- values[first[g]:last[g]]
        x <- x[!is.na(x)]
        out_val[g] <- if (length(x) == 0L) {
            NA_real_
        } else {
            do.call(method, c(list(x), method_args))
        }
    }

    out <- tibble::tibble(times[ord][last], out_val, .name_repair = "minimal")
    names(out) <- c(ts_name, val_name)
    if (isTRUE(keep_n)) {
        out$n <- as.integer(size)
    }
    if (isTRUE(keep_duration)) {
        out$duration <- (secs[last] - secs[first]) / 60
    }
    out
}

# Sequential group id; `secs` must be sorted.
resample_group_id <- function(secs, min_sec, target_sec) {
    n_obs <- length(secs)
    if (n_obs == 0L) {
        return(integer())
    }
    gap <- c(Inf, diff(secs))
    if (is.null(target_sec)) {
        return(cumsum(gap >= min_sec))
    }
    gid <- integer(n_obs)
    g <- 1L
    start <- secs[1L]
    closed <- FALSE
    gid[1L] <- 1L
    if (n_obs > 1L) {
        for (i in 2:n_obs) {
            if (closed || gap[i] >= min_sec || secs[i] - start > target_sec) {
                g <- g + 1L
                start <- secs[i]
                closed <- FALSE
            } else if (secs[i] - start == target_sec) {
                closed <- TRUE
            }
            gid[i] <- g
        }
    }
    gid
}
