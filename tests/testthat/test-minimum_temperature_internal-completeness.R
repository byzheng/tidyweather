test_that("incomplete days and internal gaps are omitted", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:(4 * 24 * 6 - 1) * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[format(times, "%H:%M") == "06:00"] <- 5
    weather <- weather[-c(1:3, 2 * 24 * 6 + 30:32,
                          (4 * 24 * 6 - 2):(4 * 24 * 6)), ]
    expect_warning(result <- minimum_temperature_internal(
        weather, timestamp, temperature, latitude = 0, longitude = 0
    ),
                   "incomplete days omitted: 2021-06-20, 2021-06-22, 2021-06-24")
    expect_equal(result$date, as.Date(c("2021-06-21", "2021-06-23")))
    expect_equal(result$temperature, c(5, 5))
})

test_that("missing temperatures and entirely missing days break coverage", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:(3 * 24 * 6 - 1) * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[format(times, "%Y-%m-%d") == "2021-06-22"] <- NA
    weather$temperature[format(times, "%Y-%m-%d %H:%M") %in%
                            c("2021-06-21 12:00", "2021-06-21 12:10")] <- NA
    weather$temperature[format(times, "%Y-%m-%d %H:%M") ==
                            "2021-06-23 06:00"] <- 5
    expect_warning(result <- minimum_temperature_internal(
        weather, timestamp, temperature, latitude = 0, longitude = 0
    ),
                   "incomplete days omitted: 2021-06-20, 2021-06-21, 2021-06-22, 2021-06-23")
    expect_equal(result$date, as.Date(character()))

    weather <- weather[format(weather$timestamp, "%Y-%m-%d") != "2021-06-22", ]
        expect_warning(result <- minimum_temperature_internal(
            weather, timestamp, temperature, latitude = 0, longitude = 0
        ),
                   "incomplete days omitted: 2021-06-20, 2021-06-21, 2021-06-22, 2021-06-23")
    expect_equal(result$date, as.Date(character()))
})

test_that("completeness follows solar day boundaries", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:(3 * 24 * 6 - 1) * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[format(times, "%H:%M") == "06:00"] <- 5
    expect_warning(result <- minimum_temperature_internal(
        weather, timestamp, temperature, latitude = 0, longitude = 0
    ), "incomplete days omitted")
    expect_true(all(result$hour >= 0 & result$hour < 24))
})

test_that("solar dates use coordinates independent of timestamp timezone", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") +
        0:(3 * 24 * 6 - 1) * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[format(times, "%H:%M") == "06:00"] <- 5
    result <- suppressWarnings(minimum_temperature_internal(
        weather, timestamp, temperature, latitude = -27.5, longitude = 153
    ))
    other_timezone <- weather
    attr(other_timezone$timestamp, "tzone") <- "UTC"
    other <- suppressWarnings(minimum_temperature_internal(
        other_timezone, timestamp, temperature, latitude = -27.5,
        longitude = 153
    ))
    expect_identical(result$date, other$date)
    expect_equal(result$temperature, other$temperature)
})

test_that("endpoints are excluded even for otherwise complete days", {
    sunsets <- sun_rise_set(as.Date("2021-06-20") + 0:2, 0, 0,
                            timezone = "UTC", flag = "set")
    boundaries <- (as.numeric(sunsets[-length(sunsets)]) +
                       as.numeric(sunsets[-1L])) / 2
    start <- boundaries[1] + 30
    end <- boundaries[2] - 30
    seconds <- seq(start, end, by = 600)
    if (tail(seconds, 1) < end) {
        seconds <- c(seconds, end)
    }
    times <- as.POSIXct(seconds, origin = "1970-01-01", tz = "UTC")
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[1] <- 5
    expect_warning(result <- minimum_temperature_internal(
        weather, timestamp, temperature, latitude = 0, longitude = 0
    ), "first or last timestamp")
    expect_equal(nrow(result), 0)
    weather$temperature[1] <- 10
    weather$temperature[length(times)] <- 5
    expect_warning(result <- minimum_temperature_internal(
        weather, timestamp, temperature, latitude = 0, longitude = 0
    ), "first or last timestamp")
    expect_equal(nrow(result), 0)
})

test_that("solar dates remain invariant across timestamp timezone labels", {
    times <- seq(as.POSIXct("2021-10-03 00:00:00", tz = "Australia/Sydney"),
                 as.POSIXct("2021-10-04 00:00:00", tz = "Australia/Sydney") - 600,
                 by = 600)
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[20] <- 5
    result <- suppressWarnings(minimum_temperature_internal(
        weather, timestamp, temperature, latitude = -33.8, longitude = 151.2
    ))
    other_timezone <- weather
    attr(other_timezone$timestamp, "tzone") <- "UTC"
    other <- suppressWarnings(minimum_temperature_internal(
        other_timezone, timestamp, temperature,
        latitude = -33.8, longitude = 151.2
    ))
    expect_identical(result$date, other$date)
    expect_equal(result$temperature, other$temperature)
})

test_that("max_gap is validated and controls the inclusive gap limit", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:47 * 3600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[c(7, 31)] <- 5
    expect_error(minimum_temperature_internal(weather, timestamp, temperature,
                                     latitude = 0, longitude = 0,
                                     max_gap = 0), "max_gap")
    expect_warning(empty <- minimum_temperature_internal(
        weather, timestamp, temperature, latitude = 0, longitude = 0
    ),
                   "incomplete days")
    expect_equal(nrow(empty), 0)
    expect_equal(nrow(suppressWarnings(minimum_temperature_internal(
        weather, timestamp, temperature, latitude = 0, longitude = 0,
        max_gap = 3600
    ))), 1)
})

test_that("the supplied example has timezone-independent solar dates", {
    path <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
    skip_if_not(file.exists(path))
    weather <- read.csv(path)
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
    result <- suppressWarnings(minimum_temperature_internal(
        weather, timestamp, temperature, latitude = -35.1583,
        longitude = 147.4575, max_lag = Inf
    ))
    other_timezone <- weather
    attr(other_timezone$timestamp, "tzone") <- "UTC"
    other <- suppressWarnings(minimum_temperature_internal(
        other_timezone, timestamp, temperature, latitude = -35.1583,
        longitude = 147.4575, max_lag = Inf
    ))
    expect_identical(result$date, other$date)
    expect_equal(result$temperature, other$temperature)
})
