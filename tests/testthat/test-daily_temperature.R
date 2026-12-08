test_that("daily temperature returns only dates and both extrema", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temperature <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, temperature = temperature)

    result <- suppressWarnings(daily_temperature(
        weather, timestamp, temperature, latitude = -27.5, longitude = 153,
        max_gap = 3600
    ))
    expect_identical(names(result), c("date", "mint", "maxt"))
    expect_equal(result$date, as.Date("2021-06-21") + 0:1)
    expect_equal(result$mint, rep(10, 2))
    expect_equal(result$maxt, rep(20, 2))

    other_timezone <- weather
    attr(other_timezone$timestamp, "tzone") <- "UTC"
    other <- suppressWarnings(daily_temperature(
        other_timezone, timestamp, temperature, latitude = -27.5,
        longitude = 153, max_gap = 3600
    ))
    expect_identical(result$date, other$date)
    expect_equal(result$mint, other$mint)
    expect_equal(result$maxt, other$maxt)
})

test_that("grouped daily temperatures retain group keys", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:71 * 3600
    temperature <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(
        timestamp = rep(times, 2),
        temperature = c(temperature, temperature - 2),
        site = rep(c("A", "B"), each = length(times))
    )

    result <- suppressWarnings(weather |>
        dplyr::group_by(site) |>
        daily_temperature(timestamp, temperature, latitude = 0,
                          longitude = 0, max_gap = 3600))
    expect_identical(names(result), c("site", "date", "mint", "maxt"))
    expect_identical(dplyr::group_vars(result), "site")
    expect_equal(result$mint, c(rep(10, 2), rep(8, 2)))
    expect_equal(result$maxt, c(rep(20, 2), rep(18, 2)))
})

test_that("dates with an unavailable extreme retain an NA value", {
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
    temperature <- rep(10, length(times))
    temperature[1] <- -20
    temperature[length(temperature) %/% 2] <- 20
    weather <- data.frame(timestamp = times, temperature = temperature)

    result <- suppressWarnings(daily_temperature(
        weather, timestamp, temperature, latitude = 0, longitude = 0,
        max_gap = 600
    ))
    expect_equal(nrow(result), 1)
    expect_true(is.na(result$mint))
    expect_equal(result$maxt, 20)
})

test_that("daily temperature forwards selectors and processing options", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    weather <- data.frame(
        observed_at = times,
        air_temp = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    )

    result <- suppressWarnings(daily_temperature(
        weather, timestamp = tidyselect::all_of("observed_at"),
        temperature = tidyselect::all_of("air_temp"),
        latitude = -27.5, longitude = 153, max_gap = 3600
    ))
    expect_identical(names(result), c("date", "mint", "maxt"))
    expect_equal(result$mint, rep(10, nrow(result)))
    expect_equal(result$maxt, rep(20, nrow(result)))
})
