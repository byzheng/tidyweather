test_that("sub-daily checking reports issues without modifying observations", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + c(0, 900, 900, 2700)
    weather <- data.frame(timestamp = times, temperature = c(10, NA, 12, 100),
                        humidity = c(80, 75, 110, 70))
    original <- weather
    result <- check_sub_daily(
        weather, c("temperature", "humidity"),
        ranges = list(temperature = c(-50, 60),
        humidity = c(0, 100))
    )
    expect_false(result$is_valid)
    expect_equal(nrow(result$duplicate_timestamps), 2)
    expect_equal(result$time_gaps$interval_seconds, 1800)
    expect_equal(result$missing_values$column, "temperature")
    expect_equal(result$extreme_values$column, c("temperature", "humidity"))
    expect_identical(weather, original)
    expect_identical(attr(result$time_gaps$start, "tzone"), "Australia/Brisbane")
    expect_error(
        check_sub_daily(
            weather, c("temperature", "humidity"),
            stop_on_error = TRUE), 
        "duplicate_timestamps"
    )
})

test_that("sub-daily checking detects configured rates only across regular intervals", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + c(0, 900, 1800, 3600, 4500)
    weather <- data.frame(timestamp = times, temperature = c(10, 11, 15, 50, 51)) |>       
        tibble::as_tibble()
    result <- check_sub_daily(
        weather, "temperature",
        slope_limits = c(temperature = 0.003),
        curvature_limits = c(temperature = 0.002)
    )
    expect_equal(result$rapid_changes$timestamp, rep(times[3], 2))
    expect_equal(result$rapid_changes$metric, c("slope", "curvature"))
    expect_equal(result$time_gaps$interval_seconds, 1800)

    weather <- data.frame(timestamp = times[1:3], temperature = c(10, 11, 12))
    expect_true(check_sub_daily(weather, "temperature")$is_valid)
    weather$temperature[2] <- NA
    expect_null(check_sub_daily(weather, "temperature",
                                slope_limits = c(temperature = 0))$rapid_changes)
    weather <- data.frame(
        timestamp = times[c(1, 2, 2, 3)],
        temperature = c(10, 20, 21, 30)
    )
    expect_null(check_sub_daily(weather, "temperature",
                                slope_limits = c(temperature = 0))$rapid_changes)
})

test_that("daily minimum is checked against nautical dawn when requested", {
    date <- as.Date("2021-06-21")
    dawn <- sun_rise_set(
        date, -27.5, 153, timezone = "Australia/Brisbane",
        angle = 12
    )
    weather <- data.frame(timestamp = dawn + c(0, 900, 1800),
                        temperature = c(10, 11, 12))
    result <- check_sub_daily(weather, "temperature", temperature_col = "temperature",
                            latitude = -27.5, longitude = 153, sunrise_tolerance = 1)
    expect_true(result$is_valid)
    weather$temperature <- c(12, 11, 10)
    result <- check_sub_daily(weather, "temperature", temperature_col = "temperature",
                            latitude = -27.5, longitude = 153, sunrise_tolerance = 1)
    expect_equal(result$sunrise_issues$difference_seconds, 1800)
    expect_false(result$is_valid)
})

test_that("sub-daily checking validates configuration and timestamp input", {
    weather <- data.frame(timestamp = as.POSIXct("2021-06-21", tz = "UTC"),
                        temperature = 10)
    expect_error(check_sub_daily(weather, "missing"), "Missing required columns")
    expect_error(check_sub_daily(weather, "temperature", sampling_interval = 0),
                "sampling_interval")
    expect_error(check_sub_daily(weather, "temperature",
                                ranges = list(temperature = c(10, 0))), "ordered")
    expect_error(check_sub_daily(weather, "temperature", slope_limits = c(other = 1)),
                "key_cols")
    expect_error(check_sub_daily(weather, "temperature", latitude = -27.5),
                "supplied together")
    weather$timestamp <- as.Date(weather$timestamp)
    expect_error(check_sub_daily(weather, "temperature"), "POSIXct")
})
