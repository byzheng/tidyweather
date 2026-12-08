test_that("daily maxima use timezone-independent solar dates", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, temperature = temp)

    plain <- suppressWarnings(maximum_temperature(
        weather, timestamp, temperature, latitude = -27.5, longitude = 153,
        max_gap = 3600
    ))
    expect_equal(nrow(plain), 2)
    expect_equal(plain$temperature, rep(20, 2))
    expect_true(all(plain$lag_ok))

    other_timezone <- weather
    attr(other_timezone$timestamp, "tzone") <- "UTC"
    other <- suppressWarnings(maximum_temperature(
        other_timezone, timestamp, temperature, latitude = -27.5,
        longitude = 153, max_gap = 3600
    ))
    expect_identical(plain$date, other$date)
    expect_equal(as.numeric(plain$timestamp), as.numeric(other$timestamp))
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

    result <- suppressWarnings(weather |>
        dplyr::group_by(site) |>
        maximum_temperature(timestamp, temperature, latitude = 0,
                            longitude = 0, max_gap = 3600))
    expect_s3_class(result, "grouped_df")
    expect_equal(as.character(result$site), rep(c("A", "B"), each = 2))
    expect_equal(result$temperature, c(rep(20, 2), rep(18, 2)))
})

test_that("maximum temperature validates inputs and excludes endpoints", {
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
    weather$temperature[1] <- 15
    expect_error(maximum_temperature(weather, timestamp, temperature),
                 "latitude and longitude must be specified")
    expect_warning(result <- maximum_temperature(
        weather, timestamp, temperature, latitude = 0, longitude = 0
    ),
                   "first or last timestamp")
    expect_equal(nrow(result), 0)
    expect_error(maximum_temperature(weather), "must be specified")
    expect_error(maximum_temperature(weather, timestamp), "must be specified")
    expect_error(maximum_temperature(
        weather, timestamp, temperature, latitude = 0, longitude = 0, max_gap = 0
    ),
                 "max_gap")
    expect_error(maximum_temperature(
        weather, timestamp, temperature, latitude = 0, longitude = 0, offset = 1
    ), "unused argument")
})

test_that("maximum ties select the earliest timestamp", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:95 * 1800
    temperature <- rep(c(10, 12, 12, 10), 24)
    weather <- data.frame(timestamp = times, temperature = temperature)
    weather$temperature[format(times, "%H:%M") == "12:00"] <- 15

    result <- suppressWarnings(maximum_temperature(
        weather, timestamp, temperature, latitude = 0, longitude = 0,
        max_gap = 1800
    ))
    expect_equal(result$timestamp[1], as.POSIXct("2021-06-21 12:00:00", tz = "UTC"))
})
