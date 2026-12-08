test_that("regular cadences are detected without adding observations", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    for (seconds in c(300, 600, 900, 1800, 3600)) {
        times <- start + (0:5) * seconds
        result <- interpolate_temperature_vec(times, 1:6)
        expect_identical(result$x, times)
        expect_equal(result$y, 1:6)
        expect_false(any(result$interpolated))
    }
})

test_that("jitter is retained and gaps use the original cadence", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + c(0, 899, 1800, 3601, 4501, 15302)
    values <- c(5, 4, 3, 1, 0, -2)
    result <- interpolate_temperature_vec(times, values)

    expect_equal(as.numeric(result$x - start, units = "secs"),
                c(0, 899, 1800, 2700, 3601, 4501, 15302))
    expect_identical(result$x[match(times, result$x)], times)
    expect_equal(result$y[match(times, result$x)], values)
    expect_equal(result$y[4], 3 + (1 - 3) * 900 / 1801)
    expect_identical(which(result$interpolated), 4L)

    near <- interpolate_temperature_vec(start + c(0, 895, 1801), c(0, 1, 2),
                                    interval = "15 min")
    expect_length(near$x, 3)
    expect_equal(near$y, c(0, 1, 2))
    expect_false(any(near$interpolated))
})

test_that("actual elapsed time controls filling and no extrapolation occurs", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + c(0, 10800, 21601)
    values <- c(0, 12, 24)
    result <- interpolate_temperature_vec(times, values, interval = "15 min")
    expect_equal(result$y[match(start + 900, result$x)], 1)
    expect_true(result$interpolated[match(start + 900, result$x)])
    expect_false(any(result$interpolated[
        result$x > start + 10800 & result$x < start + 21601
    ]))
    expect_equal(sum(result$x > start + 10800 & result$x < start + 21601), 0)

    grid <- interpolate_temperature_vec(times, values, interval = "15 min",
                                    regular = TRUE)
    expect_true(all(is.na(grid$y[grid$x > start + 10800 &
                                  grid$x < start + 21601])))
    expect_false(any(grid$interpolated[is.na(grid$y)]))
})

test_that("regular grids distinguish exact and shifted observations", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + c(0, 901, 1800, 2700)
    result <- interpolate_temperature_vec(times, c(0, 10, 20, 30),
                                      interval = "15 min", regular = TRUE)
    expect_identical(result$x, start + (0:3) * 900)
    expect_equal(result$y, c(0, 9000 / 901, 20, 30))
    expect_identical(result$interpolated, c(FALSE, TRUE, FALSE, FALSE))

    result <- interpolate_temperature_vec(times[4:1], c(30, 20, 10, 0),
                                      interval = "15 min")
    expect_identical(result$x, times)
    expect_equal(result$y, c(0, 10, 20, 30))
})

test_that("zero maximum gap disables filling", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + c(0, 1800)
    disabled <- interpolate_temperature_vec(times, c(1, 3), interval = "15 min",
                                        max_gap = 0, regular = TRUE)
    expect_equal(disabled$y, c(1, NA, 3))
    expect_false(any(disabled$interpolated))
})

test_that("spline interpolation is bounded and does not cross long gaps", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    times <- start + c(0, 1800, 3600, 18000, 19800)
    values <- c(0, 10, 11, 100, 102)
    result <- interpolate_temperature_vec(times, values, interval = "15 min",
                                      method = "spline", regular = TRUE)
    expect_equal(result$y[match(times, result$x)], values)
    expect_true(all(result$y[result$x > times[1] & result$x < times[2]] >= 0))
    expect_true(all(result$y[result$x > times[1] & result$x < times[2]] <= 10))
    expect_true(all(is.na(result$y[result$x > times[3] & result$x < times[4]])))
    expect_equal(result$y[result$x == start + 18900], 101)
})

test_that("empty and sparse data work without inventing observations", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    empty <- interpolate_temperature_vec(start[FALSE], numeric())
    expect_identical(empty$x, start[FALSE])
    expect_length(empty$y, 0)
    single <- interpolate_temperature_vec(start, 5, regular = TRUE)
    expect_equal(single$y, 5)
    expect_false(single$interpolated)
})

test_that("invalid inputs and duplicate timestamps produce clear errors", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    expect_error(interpolate_temperature_vec(start + c(0, 0), c(1, 2)), "duplicate")
    expect_error(interpolate_temperature_vec(start + c(0, 0), c(1, 1)), "duplicate")
    expect_error(interpolate_temperature_vec(as.POSIXct(NA, tz = "UTC"), 1),
                "non-missing")
    expect_error(interpolate_temperature_vec(start + c(0, 900), c(1, NA_real_)),
                "non-missing")
    expect_error(interpolate_temperature_vec(start + c(0, 900), c(NaN, 1)),
                "non-missing")
    expect_error(interpolate_temperature_vec(as.Date("2021-06-21"), 1), "POSIXct")
    expect_error(interpolate_temperature_vec(start, Inf), "finite")
    expect_error(interpolate_temperature_vec(start, 1, interval = "0 min"), "interval")
    expect_error(interpolate_temperature_vec(start, 1, interval = "foo"), "interval")
    expect_error(interpolate_temperature_vec(start, 1, max_gap = -1), "max_gap")
    expect_error(interpolate_temperature_vec(start, 1, method = "other"), "method")
    expect_error(interpolate_temperature_vec(start, 1, regular = NA), "regular")
})

test_that("timezone and elapsed cadence survive daylight saving transitions", {
    start <- as.POSIXct("2021-11-07 00:30:00", tz = "America/New_York")
    times <- start + c(0, 3600, 10800)
    result <- interpolate_temperature_vec(times, c(1, 2, 4), interval = "1 hour",
                                    regular = TRUE)
    expect_identical(attr(result$x, "tzone"), "America/New_York")
    expect_equal(as.numeric(diff(result$x), units = "secs"), rep(3600, 3))
    expect_equal(format(result$x, "%H:%M", tz = "America/New_York"),
                c("00:30", "01:30", "01:30", "02:30"))
    expect_equal(result$y, 1:4)
    expect_identical(result$interpolated, c(FALSE, FALSE, TRUE, FALSE))
})

test_that("data frame interpolation retains groups and original metadata", {
    start <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane")
    weather <- data.frame(
        Site = factor(rep(c("A", "B"), each = 3), levels = c("A", "B", "C")),
        timestamp = start + c(2700, 0, 900, 10800, 0, 3600),
        temperature = c(3, 0, 1, 13, 10, 11),
        quality = factor(c("c", "a", "b", "c", "a", "b"))
    )
    grouped <- dplyr::group_by(weather, Site, .drop = FALSE)
    original <- grouped
    result <- grouped |> interpolate_temperature(timestamp, temperature)

    expect_identical(grouped, original)
    expect_identical(dplyr::group_vars(result), "Site")
    expect_identical(levels(result$Site), c("A", "B", "C"))
    expect_equal(nrow(result), 8)
    a <- result[result$Site == "A", ]
    b <- result[result$Site == "B", ]
    expect_equal(as.numeric(a$timestamp - start, units = "secs"),
                 c(0, 900, 1800, 2700))
    expect_equal(as.numeric(b$timestamp - start, units = "secs"),
                 c(0, 3600, 7200, 10800))
    expect_equal(a$temperature, 0:3)
    expect_equal(b$temperature, 10:13)
    expect_identical(a$interpolated, c(FALSE, FALSE, TRUE, FALSE))
    expect_identical(b$interpolated, c(FALSE, FALSE, TRUE, FALSE))
    expect_equal(as.character(a$quality), c("a", "b", NA, "c"))
    expect_equal(as.character(b$quality), c("a", "b", NA, "c"))
    expect_identical(attr(result$timestamp, "tzone"), "Australia/Brisbane")
})

test_that("data frame selectors work and regular grids retain only exact metadata", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    weather <- data.frame(
        observed_at = start + c(0, 901, 1800, 2700),
        air_temp = c(0, 10, 20, 30),
        quality = c("a", "b", "c", "d")
    )
    result <- interpolate_temperature(weather, timestamp = observed_at,
                                      temperature = air_temp,
                                      interval = "15 min", regular = TRUE)
    expect_identical(result$observed_at, start + (0:3) * 900)
    expect_equal(result$air_temp, c(0, 9000 / 901, 20, 30))
    expect_equal(result$quality, c("a", NA, "c", "d"))
    expect_identical(result$interpolated, c(FALSE, TRUE, FALSE, FALSE))
    expect_identical(names(result), c("observed_at", "air_temp", "quality",
                                      "interpolated"))

    selected <- interpolate_temperature(
        weather, timestamp = tidyselect::all_of("observed_at"),
        temperature = tidyselect::starts_with("air_"), interval = "15 min"
    )
    expect_identical(selected$observed_at, weather$observed_at)
    expect_equal(selected$air_temp, weather$air_temp)
})

test_that("regular data frame output leaves long gaps missing", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    weather <- data.frame(timestamp = start + c(0, 14400),
                          temperature = c(1, 5), quality = c("a", "b"))
    result <- interpolate_temperature(
        weather, timestamp, temperature, interval = "1 hour", regular = TRUE
    )
    expect_equal(result$temperature, c(1, NA, NA, NA, 5))
    expect_equal(result$quality, c("a", NA, NA, NA, "b"))
    expect_false(any(result$interpolated))
})

test_that("data frame interpolation validates columns and observations", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    weather <- data.frame(timestamp = start + c(0, 900),
                          temperature = c(1, 2), site = c("A", "A"))
    expect_error(interpolate_temperature(1), "data frame")
    expect_error(interpolate_temperature(weather), "must be supplied")
    expect_error(interpolate_temperature(
        weather, timestamp = timestamp, temperature = timestamp
    ),
                 "different column")
    expect_error(interpolate_temperature(
        weather, timestamp = missing_column, temperature = temperature
    ))
    expect_error(interpolate_temperature(
        dplyr::group_by(weather, timestamp), timestamp, temperature
    ), "grouping columns")
    expect_error(interpolate_temperature(
        transform(weather, interpolated = FALSE), timestamp, temperature
    ), "already contain")
    weather$temperature[2] <- NA
    expect_error(interpolate_temperature(weather, timestamp, temperature),
                 "non-missing")
    weather$temperature[2] <- 2
    weather$timestamp[2] <- weather$timestamp[1]
    expect_error(interpolate_temperature(weather, timestamp, temperature),
                 "duplicate")
})

test_that("empty data frames retain their schema and grouping", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    empty <- data.frame(site = factor(character(), levels = "A"),
                        timestamp = start[FALSE], temperature = numeric())
    grouped <- dplyr::group_by(empty, site, .drop = FALSE)
    result <- interpolate_temperature(grouped, timestamp, temperature)
    expect_equal(nrow(result), 0)
    expect_identical(dplyr::group_vars(result), "site")
    expect_identical(result$timestamp, empty$timestamp)
    expect_identical(result$interpolated, logical())
    expect_error(interpolate_temperature(
        grouped, timestamp, temperature, max_gap = -1
    ), "max_gap")
    expect_equal(nrow(interpolate_temperature(
        dplyr::group_by(empty, site), timestamp, temperature
    )), 0)
})
