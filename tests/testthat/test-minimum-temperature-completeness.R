test_that("incomplete days and internal gaps are omitted", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:(4 * 24 * 6 - 1) * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[format(times, "%H:%M") == "06:00"] <- 5
    weather <- weather[-c(1:3, 2 * 24 * 6 + 30:32,
                          (4 * 24 * 6 - 2):(4 * 24 * 6)), ]
    expect_warning(result <- minimum_temperature(weather, timestamp, temperature),
                   "incomplete days omitted: 2021-06-21, 2021-06-23, 2021-06-24")
    expect_equal(result$date, as.Date("2021-06-22"))
    expect_equal(result$temperature, 5)
})

test_that("missing temperatures and entirely missing days break coverage", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:(3 * 24 * 6 - 1) * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[format(times, "%Y-%m-%d") == "2021-06-22"] <- NA
    weather$temperature[format(times, "%Y-%m-%d %H:%M") %in%
                            c("2021-06-21 12:00", "2021-06-21 12:10")] <- NA
    weather$temperature[format(times, "%Y-%m-%d %H:%M") ==
                            "2021-06-23 06:00"] <- 5
    expect_warning(result <- minimum_temperature(weather, timestamp, temperature),
                   "incomplete days omitted: 2021-06-21, 2021-06-22")
    expect_equal(result$date, as.Date("2021-06-23"))

    weather <- weather[format(weather$timestamp, "%Y-%m-%d") != "2021-06-22", ]
        expect_warning(result <- minimum_temperature(weather, timestamp, temperature),
                   "incomplete days omitted: 2021-06-21, 2021-06-22")
    expect_equal(result$date, as.Date("2021-06-23"))
})

test_that("completeness follows shifted day boundaries", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:(3 * 24 * 6 - 1) * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[format(times, "%H:%M") == "06:00"] <- 5
    expect_warning(result <- minimum_temperature(weather, timestamp, temperature,
                                                  offset = 3),
                   "incomplete days omitted: 2021-06-20, 2021-06-23")
    expect_equal(result$date, as.Date(c("2021-06-21", "2021-06-22")))
    expect_equal(result$hour, c(3, 3))
})

test_that("completeness follows sunrise-centred boundaries", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") +
        0:(3 * 24 * 6 - 1) * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[format(times, "%H:%M") == "06:00"] <- 5
    expect_warning(result <- minimum_temperature(weather, timestamp, temperature,
                                                  latitude = -27.5,
                                                  longitude = 153),
                   "incomplete days omitted: 2021-06-21, 2021-06-24")
    expect_equal(result$date, as.Date(c("2021-06-22", "2021-06-23")))
    expect_equal(result$temperature, c(5, 5))
})

test_that("endpoints are excluded even for otherwise complete days", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:143 * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[1] <- 5
    expect_warning(result <- minimum_temperature(weather, timestamp, temperature),
                   "first or last timestamp")
    expect_equal(nrow(result), 0)
    weather$temperature[1] <- 10
    weather$temperature[144] <- 5
    expect_warning(result <- minimum_temperature(weather, timestamp, temperature),
                   "first or last timestamp")
    expect_equal(nrow(result), 0)
})

test_that("coverage respects local daylight-saving day lengths", {
    times <- seq(as.POSIXct("2021-10-03 00:00:00", tz = "Australia/Sydney"),
                 as.POSIXct("2021-10-04 00:00:00", tz = "Australia/Sydney") - 600,
                 by = 600)
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[20] <- 5
    result <- minimum_temperature(weather, timestamp, temperature)
    expect_equal(result$date, as.Date("2021-10-03"))
    expect_equal(result$temperature, 5)
})

test_that("max_gap is validated and controls the inclusive gap limit", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:23 * 3600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[7] <- 5
    expect_error(minimum_temperature(weather, timestamp, temperature,
                                     max_gap = 0), "max_gap")
    expect_warning(empty <- minimum_temperature(weather, timestamp, temperature),
                   "incomplete days")
    expect_equal(nrow(empty), 0)
    expect_equal(nrow(minimum_temperature(weather, timestamp, temperature,
                                          max_gap = 3600)), 1)
})

test_that("the supplied example yields the local-date minima", {
    path <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
    skip_if_not(file.exists(path))
    weather <- read.csv(path)
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
    result <- minimum_temperature(weather, timestamp, temperature, max_lag = Inf)
    dates <- as.Date(weather$timestamp, tz = "Australia/Brisbane")
    expected <- tapply(weather$temperature, dates, min)
    expect_equal(format(result$date), names(expected))
    expect_equal(result$temperature, unname(as.numeric(expected)))
})
