t0 <- as.POSIXct("2021-06-21 10:00", tz = "Australia/Brisbane")
mk <- function(minutes, temperature) {
    data.frame(timestamp = t0 + 60 * minutes, temperature = temperature)
}
mins <- function(x) as.numeric(difftime(x, t0, units = "mins"))

test_that("regular low-frequency data are unchanged", {
    d <- mk(c(0, 15, 30), c(20, 20.5, 21))
    out <- resample_sub_daily(d, timestamp, temperature)
    expect_equal(out$timestamp, d$timestamp)
    expect_equal(out$temperature, d$temperature)
})

test_that("irregular mixed-frequency data are aggregated sequentially", {
    d <- mk(c(0, 15, 16, 17, 30, 45), c(20, 20.5, 20.6, 20.4, 21, 21.5))
    out <- resample_sub_daily(d, timestamp, temperature, n = TRUE, duration = TRUE)
    expect_equal(mins(out$timestamp), c(0, 17, 30, 45))
    expect_equal(out$temperature, c(20, 20.5, 21, 21.5))
    expect_equal(out$n, c(1L, 3L, 1L, 1L))
    expect_equal(out$duration, c(0, 2, 0, 0))
})

test_that("target_interval = NULL collapses continuous data", {
    d <- mk(0:60, 0:60)
    out <- resample_sub_daily(d, timestamp, temperature)
    expect_equal(nrow(out), 1)
    expect_equal(mins(out$timestamp), 60)
    expect_equal(out$temperature, 30)
})

test_that("target_interval limits group duration", {
    d <- mk(0:60, 0:60)
    out <- resample_sub_daily(d, timestamp, temperature, target_interval = 15, n = TRUE)
    expect_equal(mins(out$timestamp), c(15, 31, 47, 60))
    expect_equal(out$temperature, c(7.5, 23.5, 39.5, 54))
    expect_equal(out$n, c(16L, 16L, 16L, 13L))
})

test_that("exact thresholds are respected", {
    # interval equal to min_interval is kept
    expect_equal(nrow(resample_sub_daily(mk(c(0, 10), c(1, 2)), timestamp, temperature)), 2)
    expect_equal(nrow(resample_sub_daily(mk(c(0, 9), c(1, 2)), timestamp, temperature)), 1)
    # observation reaching target_interval is included and closes the group
    out <- resample_sub_daily(mk(c(0, 5, 10, 11), c(1, 2, 3, 4)),
                              timestamp, temperature, min_interval = 20, target_interval = 10)
    expect_equal(mins(out$timestamp), c(10, 11))
    # observation exceeding target_interval starts a new group
    out <- resample_sub_daily(mk(c(0, 5, 11), c(1, 2, 3)),
                              timestamp, temperature, min_interval = 20, target_interval = 10)
    expect_equal(mins(out$timestamp), c(5, 11))
})

test_that("single observations and empty data work", {
    d <- mk(0, 20)
    expect_equal(resample_sub_daily(d, timestamp, temperature)$temperature, 20)
    expect_equal(nrow(resample_sub_daily(d[0, ], timestamp, temperature)), 0)
})

test_that("final observation closes the last group", {
    out <- resample_sub_daily(mk(c(0, 20, 21, 22), c(1, 2, 3, 4)), timestamp, temperature)
    expect_equal(mins(out$timestamp), c(0, 22))
    expect_equal(out$temperature, c(1, 3))
})

test_that("missing values are handled", {
    d <- mk(c(0, 1, 2, 30, 31, 60), c(1, NA, 3, NA, NA, NA))
    out <- resample_sub_daily(d, timestamp, temperature)
    expect_equal(out$temperature, c(2, NA, NA))
    expect_false(any(is.nan(out$temperature)))
})

test_that("duplicate timestamps are aggregated and unsorted data sorted", {
    d <- mk(c(30, 0, 0, 15), c(4, 1, 3, 5))
    out <- resample_sub_daily(d, timestamp, temperature)
    expect_equal(mins(out$timestamp), c(0, 15, 30))
    expect_equal(out$temperature, c(2, 5, 4))
})

test_that("grouped data are processed independently", {
    d <- rbind(
        cbind(site = "a", mk(0:20, 1)),
        cbind(site = "b", mk(c(0, 30), c(5, 6)))
    )
    out <- resample_sub_daily(dplyr::group_by(d, site), timestamp, temperature, n = TRUE)
    expect_s3_class(out, "grouped_df")
    expect_equal(out$site, c("a", "b", "b"))
    expect_equal(out$n, c(21L, 1L, 1L))
})

test_that("custom method, columns and invalid input", {
    d <- mk(0:3, c(1, 5, 3, 2))
    expect_equal(resample_sub_daily(d, timestamp, temperature, method = max)$temperature, 5)
    names(d) <- c("time", "x")
    expect_equal(resample_sub_daily(d, time, x, method = max)$x, 5)
    expect_error(resample_sub_daily(mk(0, 1), timestamp, temperature, min_interval = 0))
    expect_error(resample_sub_daily(mk(0, 1), timestamp, temperature, target_interval = -1))
    expect_error(resample_sub_daily(data.frame(timestamp = 1, temperature = 1), timestamp, temperature))
    bad <- mk(c(0, 1), c(1, 2))
    bad$timestamp[1] <- NA
    expect_error(resample_sub_daily(bad, timestamp, temperature), "missing")
})
