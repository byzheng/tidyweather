test_that("regular cadences are detected without adding observations", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    for (seconds in c(300, 600, 900, 1800, 3600)) {
        times <- start + (0:5) * seconds
        result <- interpolate_temperature(times, 1:6)
        expect_identical(result$x, times)
        expect_equal(result$y, 1:6)
        expect_false(any(result$interpolated))
    }
})

test_that("jitter is retained and gaps use the original cadence", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + c(0, 899, 1800, 3601, 4501, 15302)
    values <- c(5, 4, 3, 1, 0, -2)
    result <- interpolate_temperature(times, values)

    expect_equal(as.numeric(result$x - start, units = "secs"),
                c(0, 899, 1800, 2700, 3601, 4501, 15302))
    expect_identical(result$x[match(times, result$x)], times)
    expect_equal(result$y[match(times, result$x)], values)
    expect_equal(result$y[4], 3 + (1 - 3) * 900 / 1801)
    expect_identical(which(result$interpolated), 4L)

    near <- interpolate_temperature(start + c(0, 895, 1801), c(0, NA, 2),
                                    interval = "15 min")
    expect_length(near$x, 3)
    expect_equal(near$y[2], 2 * 895 / 1801)
    expect_true(near$interpolated[2])
})

test_that("actual elapsed time controls filling and no extrapolation occurs", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + c(-900, 0, 900, 10800, 11700, 22501, 23401)
    values <- c(NA, 0, NA, 12, NA, 24, NA)
    result <- interpolate_temperature(times, values, interval = "15 min")
    expect_equal(result$y[match(start + 900, result$x)], 1)
    expect_true(result$interpolated[match(start + 900, result$x)])
    expect_true(is.na(result$y[match(start + 11700, result$x)]))
    expect_true(is.na(result$y[1]))
    expect_true(is.na(result$y[nrow(result)]))
    expect_false(any(result$interpolated[
        result$x > start + 10800 & result$x < start + 22501
    ]))
    expect_equal(sum(result$x > start + 10800 & result$x < start + 22501), 1)

    grid <- interpolate_temperature(times, values, interval = "15 min",
                                    regular = TRUE)
    expect_true(all(is.na(grid$y[grid$x > start + 10800 &
                                  grid$x < start + 22501])))
    expect_false(any(grid$interpolated[is.na(grid$y)]))
})

test_that("regular grids distinguish exact and shifted observations", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + c(0, 901, 1800, 2700)
    result <- interpolate_temperature(times, c(0, 10, 20, 30),
                                      interval = "15 min", regular = TRUE)
    expect_identical(result$x, start + (0:3) * 900)
    expect_equal(result$y, c(0, 9000 / 901, 20, 30))
    expect_identical(result$interpolated, c(FALSE, TRUE, FALSE, FALSE))

    result <- interpolate_temperature(times[4:1], c(30, 20, 10, 0),
                                      interval = "15 min")
    expect_identical(result$x, times)
    expect_equal(result$y, c(0, 10, 20, 30))
})

test_that("missing temperatures are filled only between eligible observations", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + (0:4) * 900
    result <- interpolate_temperature(times, c(NA, 1, NA, 3, NA))
    expect_equal(result$y, c(NA, 1, 2, 3, NA))
    expect_identical(result$interpolated, c(FALSE, FALSE, TRUE, FALSE, FALSE))
    disabled <- interpolate_temperature(times, c(NA, 1, NA, 3, NA), max_gap = 0)
    expect_true(is.na(disabled$y[3]))
    expect_false(any(disabled$interpolated))
})

test_that("spline interpolation is bounded and does not cross long gaps", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + c(0, 1800, 3600, 18000, 19800)
    values <- c(0, 10, 11, 100, 102)
    result <- interpolate_temperature(times, values, interval = "15 min",
                                      method = "spline", regular = TRUE)
    expect_equal(result$y[match(times, result$x)], values)
    expect_true(all(result$y[result$x > times[1] & result$x < times[2]] >= 0))
    expect_true(all(result$y[result$x > times[1] & result$x < times[2]] <= 10))
    expect_true(all(is.na(result$y[result$x > times[3] & result$x < times[4]])))
    expect_equal(result$y[result$x == start + 18900], 101)
})

test_that("empty and sparse data work without inventing observations", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    empty <- interpolate_temperature(start[FALSE], numeric())
    expect_identical(empty$x, start[FALSE])
    expect_length(empty$y, 0)
    single <- interpolate_temperature(start, 5, regular = TRUE)
    expect_equal(single$y, 5)
    expect_false(single$interpolated)
    missing <- interpolate_temperature(start + c(0, 900, 1800),
                                       c(NA, 5, NA), regular = TRUE)
    expect_equal(missing$y, c(NA, 5, NA))
    all_missing <- interpolate_temperature(start + c(0, 900), c(NA_real_, NA_real_))
    expect_true(all(is.na(all_missing$y)))
})

test_that("invalid inputs and duplicate timestamps produce clear errors", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    expect_error(interpolate_temperature(start + c(0, 0), c(1, 2)), "duplicate")
    expect_error(interpolate_temperature(start + c(0, 0), c(1, 1)), "duplicate")
    expect_error(interpolate_temperature(as.POSIXct(NA, tz = "UTC"), 1),
                 "non-missing")
    expect_error(interpolate_temperature(as.Date("2021-06-21"), 1), "POSIXct")
    expect_error(interpolate_temperature(start, Inf), "finite")
    expect_error(interpolate_temperature(start, 1, interval = "0 min"), "interval")
    expect_error(interpolate_temperature(start, 1, interval = "foo"), "interval")
    expect_error(interpolate_temperature(start, 1, max_gap = -1), "max_gap")
    expect_error(interpolate_temperature(start, 1, method = "other"), "method")
    expect_error(interpolate_temperature(start, 1, regular = NA), "regular")
})

test_that("timezone and elapsed cadence survive daylight saving transitions", {
    start <- as.POSIXct("2021-11-07 00:30:00", tz = "America/New_York")
    times <- start + c(0, 3600, 10800)
    result <- interpolate_temperature(times, c(1, 2, 4), interval = "1 hour",
                                      regular = TRUE)
    expect_identical(attr(result$x, "tzone"), "America/New_York")
    expect_equal(as.numeric(diff(result$x), units = "secs"), rep(3600, 3))
    expect_equal(format(result$x, "%H:%M", tz = "America/New_York"),
                 c("00:30", "01:30", "01:30", "02:30"))
    expect_equal(result$y, 1:4)
    expect_identical(result$interpolated, c(FALSE, FALSE, TRUE, FALSE))
})
