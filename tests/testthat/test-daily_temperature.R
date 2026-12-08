test_that("daily temperature returns only dates and both extrema", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temperature <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, temperature = temperature)

    result <- daily_temperature(weather, timestamp, temperature, max_gap = 3600)
    expect_identical(names(result), c("date", "mint", "maxt"))
    expect_equal(result$date, as.Date("2021-06-21") + 0:2)
    expect_equal(result$mint, rep(10, 3))
    expect_equal(result$maxt, rep(20, 3))
})

test_that("grouped daily temperatures retain group keys", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:71 * 3600
    temperature <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(
        timestamp = rep(times, 2),
        temperature = c(temperature, temperature - 2),
        site = rep(c("A", "B"), each = length(times))
    )

    result <- weather |>
        dplyr::group_by(site) |>
        daily_temperature(timestamp, temperature, max_gap = 3600)
    expect_identical(names(result), c("site", "date", "mint", "maxt"))
    expect_identical(dplyr::group_vars(result), "site")
    expect_equal(result$mint, c(rep(10, 3), rep(8, 3)))
    expect_equal(result$maxt, c(rep(20, 3), rep(18, 3)))
})

test_that("dates with an unavailable extreme retain an NA value", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + 0:47 * 1800
    temperature <- 15 + 5 * cos(2 * pi * (0:47 / 2 - 18) / 24)
    temperature[1] <- -20
    weather <- data.frame(timestamp = times, temperature = temperature)

    result <- suppressWarnings(daily_temperature(
        weather, timestamp, temperature, max_gap = 1800
    ))
    first_day <- result[result$date == as.Date("2021-06-21"), ]
    expect_equal(nrow(first_day), 1)
    expect_true(is.na(first_day$mint))
    expect_equal(first_day$maxt, 20)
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
        offset = 6, max_gap = 3600
    ))
    expect_identical(names(result), c("date", "mint", "maxt"))
    expect_equal(result$mint, rep(10, nrow(result)))
    expect_equal(result$maxt, rep(20, nrow(result)))
})
