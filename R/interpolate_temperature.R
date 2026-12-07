#' Interpolate gaps in station temperature observations
#'
#' Fill missing temperatures only between valid observations no more than
#' `max_gap` hours apart. Elapsed seconds are used for intervals, including
#' across daylight saving time transitions. Missing or non-finite timestamps
#' and duplicate timestamps are errors.
#'
#' With `regular = FALSE`, all original timestamps and valid temperatures
#' are retained. Within eligible gaps, missing timestamps are generated at
#' multiples of the interval from the preceding valid observation. A candidate
#' within 5% of an interval of an existing timestamp is not inserted.
#'
#' With `regular = TRUE`, the grid starts at the earliest input timestamp and
#' advances by the interval in elapsed seconds, ending at or before the latest
#' input timestamp. Only an exact timestamp match is considered an original
#' observation; other grid values are estimates, even for small shifts.
#'
#' Automatic interval detection selects the most populated cluster of
#' consecutive timestamp differences within 1% (at least two seconds), using
#' the shortest cluster in a tie. Its median is snapped to a standard 5, 10,
#' 15, 30, or 60 minute interval when within 1%. Detection can be unreliable
#' when the usual interval is not represented; supply `interval` in that case.
#' Fewer than two timestamps require no interval.
#'
#' @param x A vector of finite, non-missing `POSIXct` timestamps.
#' @param y Numeric temperatures, with `NA` for missing observations.
#' @param interval A positive interval such as `"15 min"` or `"1 hour"`,
#'   or `NULL` to estimate it. Seconds, minutes, hours, and days are supported.
#' @param max_gap Maximum elapsed time in hours between bounding valid
#'   temperatures for interpolation. Defaults to 3.
#' @param method `"linear"` or `"spline"`. The spline uses a monotone cubic
#'   interpolation within each connected segment, falling back to linear for
#'   two observations.
#' @param regular If `TRUE`, return a regular grid; otherwise retain the
#'   original timestamps and insert eligible missing timestamps.
#'
#' @return A data frame sorted by time, with `x` in the input time zone, `y`,
#'   and logical `interpolated`. Missing values and exact original observations
#'   have `interpolated = FALSE`. No extrapolation is performed.
#' @examples
#' times <- as.POSIXct("2021-06-21 00:00:00", tz = "Australia/Brisbane") +
#'   c(0, 900, 2700, 3600)
#' temperatures <- c(3, 2, 0, 1)
#' interpolate_temperature(times, temperatures)
#' interpolate_temperature(times, temperatures, interval = "15 min",
#'                         regular = TRUE)
#' @export
interpolate_temperature <- function(x, y, interval = NULL, max_gap = 3,
                                    method = "linear", regular = FALSE) {
    if (!inherits(x, "POSIXct")) {
        stop("x must be a POSIXct vector")
    }
    if (!is.numeric(y) || length(x) != length(y)) {
        stop("y must be numeric and have the same length as x")
    }
    times <- as.numeric(x)
    if (any(!is.finite(times))) {
        stop("x must contain finite, non-missing timestamps")
    }
    if (any(!is.finite(y) & !is.na(y))) {
        stop("non-missing temperatures must be finite")
    }
    if (!is.numeric(max_gap) || length(max_gap) != 1L ||
        !is.finite(max_gap) || max_gap < 0) {
        stop("max_gap must be a single non-negative finite number")
    }
    if (!is.character(method) || length(method) != 1L ||
        is.na(method) || !method %in% c("linear", "spline")) {
        stop("method must be 'linear' or 'spline'")
    }
    if (!is.logical(regular) || length(regular) != 1L || is.na(regular)) {
        stop("regular must be TRUE or FALSE")
    }

    interval_seconds <- NULL
    if (!is.null(interval)) {
        if (!is.character(interval) || length(interval) != 1L || is.na(interval)) {
            stop("interval must be a positive duration such as '15 min'")
        }
        parts <- regmatches(
            interval,
            regexec("^\\s*([0-9]+(?:\\.[0-9]+)?)\\s*(seconds?|secs?|s|minutes?|mins?|hours?|hrs?|days?)\\s*$",
                    interval, ignore.case = TRUE, perl = TRUE)
        )[[1L]]
        if (length(parts) != 3L) {
            stop("interval must be a positive duration such as '15 min'")
        }
        unit <- tolower(parts[3L])
        multiplier <- if (startsWith(unit, "d")) 86400 else if (
            startsWith(unit, "h")) 3600 else if (startsWith(unit, "m")) 60 else 1
        interval_seconds <- as.numeric(parts[2L]) * multiplier
        if (!is.finite(interval_seconds) || interval_seconds <= 0) {
            stop("interval must be a positive finite duration")
        }
    }

    order_x <- order(times)
    times <- times[order_x]
    y <- y[order_x]
    if (anyDuplicated(times)) {
        stop("x must not contain duplicate timestamps")
    }
    if (is.null(interval_seconds) && length(times) >= 2L) {
        differences <- sort(diff(times))
        ends <- findInterval(differences + pmax(2, differences * 0.01),
                             differences)
        counts <- ends - seq_along(differences) + 1L
        first <- which.max(counts)
        interval_seconds <- stats::median(differences[first:ends[first]])
        common <- c(300, 600, 900, 1800, 3600)
        nearest <- which.min(abs(common - interval_seconds))
        if (abs(common[nearest] - interval_seconds) <= common[nearest] * 0.01) {
            interval_seconds <- common[nearest]
        }
    }

    output_times <- times
    valid <- which(!is.na(y))
    if (length(times) >= 2L && regular) {
        output_times <- seq(times[1L], times[length(times)], by = interval_seconds)
    } else if (length(valid) >= 2L && !regular) {
        left <- valid[-length(valid)]
        right <- valid[-1L]
        gaps <- times[right] - times[left]
        tolerance <- interval_seconds * 0.05
        eligible <- which(gaps <= max_gap * 3600 &
                        gaps > interval_seconds + tolerance)
        inserted <- lapply(eligible, function(i) {
            count <- ceiling((gaps[i] - tolerance) / interval_seconds) - 1
            candidates <- times[left[i]] + seq_len(count) * interval_seconds
            before <- findInterval(candidates, times)
            after <- pmin(before + 1L, length(times))
            keep <- (candidates - times[before] > tolerance) &
                (times[after] - candidates > tolerance)
            candidates[keep]
        })
        output_times <- sort(c(times, unlist(inserted, use.names = FALSE)))
    }

    original <- match(output_times, times)
    result <- rep(NA_real_, length(output_times))
    result[!is.na(original)] <- y[original[!is.na(original)]]
    estimated <- rep(FALSE, length(output_times))
    if (length(valid) >= 2L) {
        valid_times <- times[valid]
        valid_y <- y[valid]
        left <- findInterval(output_times, valid_times)
        candidates <- which(is.na(result) & left > 0L & left < length(valid))
        if (length(candidates)) {
            index <- left[candidates]
            eligible <- valid_times[index + 1L] - valid_times[index] <= max_gap * 3600
            candidates <- candidates[eligible]
            index <- index[eligible]
            if (length(candidates)) {
                if (method == "linear") {
                    fraction <- (output_times[candidates] - valid_times[index]) /
                        (valid_times[index + 1L] - valid_times[index])
                    result[candidates] <- valid_y[index] +
                        fraction * (valid_y[index + 1L] - valid_y[index])
                } else {
                    segment <- cumsum(c(1L, diff(valid_times) > max_gap * 3600))
                    for (group in unique(segment[index])) {
                        observations <- which(segment == group)
                        targets <- candidates[segment[index] == group]
                        if (length(observations) == 2L) {
                            result[targets] <- stats::approx(
                                valid_times[observations], valid_y[observations],
                                xout = output_times[targets]
                            )$y
                        } else {
                            interpolate <- stats::splinefun(
                                valid_times[observations], valid_y[observations],
                                method = "monoH.FC"
                            )
                            result[targets] <- interpolate(output_times[targets])
                        }
                    }
                }
                estimated[candidates] <- TRUE
            }
        }
    }
    output_x <- structure(output_times, class = c("POSIXct", "POSIXt"),
                          tzone = attr(x, "tzone"))
    data.frame(x = output_x, y = result, interpolated = estimated)
}
