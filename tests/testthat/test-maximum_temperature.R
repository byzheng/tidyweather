test_that("daily maxima are selected by local date and offset", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, temperature = temp)

    plain <- maximum_temperature(weather, timestamp, temperature, max_gap = 3600)
    expect_equal(nrow(plain), 3)
    expect_equal(plain$hour, rep(18, 3))
    expect_equal(plain$temperature, rep(20, 3))
    expect_true(all(plain$lag_ok))

    shifted <- suppressWarnings(maximum_temperature(
        weather, timestamp, temperature, offset = 6, max_gap = 3600
    ))
    expect_equal(shifted$hour, rep(12, nrow(shifted)))
    expect_equal(format(shifted$timestamp[1], "%H"), "18")
})

test_that("solar dates center sunset on noon", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, temperature = temp)

    result <- suppressWarnings(maximum_temperature(
        weather, timestamp, temperature,
        latitude = -27.5, longitude = 153, max_gap = 3600
    ))
    expect_s3_class(result$shifted_timestamp, "POSIXct")
    expect_true(all(result$hour >= 11 & result$hour <= 13))
    expect_true(all(result$temperature == 20))
})

test_that("grouped maxima retain grouping columns", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(
        timestamp = rep(times, 2),
        temperature = c(temp, temp - 2),
        site = rep(c("A", "B"), each = length(times))
    )

    result <- weather |>
        dplyr::group_by(site) |>
        maximum_temperature(timestamp, temperature, max_gap = 3600)
    expect_s3_class(result, "grouped_df")
    expect_equal(as.character(result$site), rep(c("A", "B"), each = 3))
    expect_equal(result$temperature, c(rep(20, 3), rep(18, 3)))
})

test_that("maximum temperature validates inputs and excludes endpoints", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:143 * 600
    weather <- data.frame(timestamp = times, temperature = 10)
    weather$temperature[1] <- 15
    expect_warning(result <- maximum_temperature(weather, timestamp, temperature),
                   "first or last timestamp")
    expect_equal(nrow(result), 0)
    expect_error(maximum_temperature(weather), "must be specified")
    expect_error(maximum_temperature(weather, timestamp), "must be specified")
    expect_error(maximum_temperature(weather, timestamp, temperature, max_gap = 0),
                 "max_gap")
})

test_that("maximum ties select the earliest timestamp", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:47 * 1800
    temperature <- rep(c(10, 12, 12, 10), 12)
    weather <- data.frame(timestamp = times, temperature = temperature)
    weather$temperature[format(times, "%H:%M") == "12:00"] <- 15

    result <- maximum_temperature(
        weather, timestamp, temperature, max_gap = 1800
    )
    expect_equal(result$timestamp[1], as.POSIXct("2021-06-21 12:00:00", tz = "UTC"))
})
