test_that("independent checks and assertions work in pipelines", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + c(0, 600, 1800)
    weather <- data.frame(observed_at = times, air_temp = c(10, 11, 12))

    expect_true(check_sub_daily_times(weather["observed_at"], timestamp = observed_at))
    expect_true(check_sub_daily_temperature(weather, timestamp = observed_at,
                                        temperature = air_temp))
    expect_true(check_sub_daily(weather, timestamp = observed_at, temperature = air_temp))
    result <- weather |>
        assert_sub_daily_times(timestamp = observed_at) |>
        assert_sub_daily_temperature(timestamp = observed_at, temperature = air_temp) |>
        assert_sub_daily(timestamp = observed_at, temperature = air_temp)
    expect_identical(result, weather)
    expect_false(withVisible(assert_sub_daily_times(weather, observed_at))$visible)

    grouped <- dplyr::group_by(dplyr::mutate(weather, site = "a"), site)
    expect_identical(
        assert_sub_daily(grouped, timestamp = tidyselect::all_of("observed_at"),
                        temperature = tidyselect::starts_with("air_")),
        grouped
    )
})

test_that("groups can have the same valid timestamps", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + c(0, 900, 1800)
    weather <- data.frame(
        site = rep(c("a", "b"), each = 3),
        timestamp = rep(times, 2),
        temperature = c(10, 11, 12, 20, 21, 22)
    )
    grouped <- dplyr::group_by(weather, site)

    expect_true(check_sub_daily(grouped, slope_limit = 0.002))
    expect_true(check_sub_daily_times(grouped))
    expect_true(check_sub_daily_temperature(grouped, slope_limit = 0.002))
    expect_identical(assert_sub_daily(grouped, slope_limit = 0.002), grouped)
    expect_identical(assert_sub_daily_times(grouped), grouped)
    expect_identical(assert_sub_daily_temperature(grouped, slope_limit = 0.002), grouped)

    grouped$timestamp[grouped$site == "b"] <- times + 86400
    expect_true(check_sub_daily(grouped, slope_limit = 0.002))
})

test_that("grouped checks identify issues within each group", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + c(0, 900, 1800)
    weather <- data.frame(
        site = factor(rep(c("a", "b"), each = 3), levels = c("a", "b", "empty")),
        observed_at = rep(times, 2),
        air_temp = c(10, 11, 12, 20, 21, 100)
    )
    grouped <- dplyr::group_by(weather, site, .drop = FALSE)
    result <- check_sub_daily_temperature(
        grouped, timestamp = tidyselect::all_of("observed_at"),
        temperature = tidyselect::starts_with("air_"), temperature_range = c(0, 50)
    )
    expect_match(result, "site = b: 1 temperatures outside the allowed range")
    expect_false(grepl("site = a|site = empty", result))
    expect_error(
        assert_sub_daily_temperature(grouped, observed_at, air_temp,
                                     temperature_range = c(0, 50)),
        "site = b"
    )

    grouped$observed_at[5] <- grouped$observed_at[4]
    expect_match(check_sub_daily_times(grouped, observed_at),
                 "site = b: 2 rows with duplicate timestamps")
    expect_match(check_sub_daily(grouped, observed_at, air_temp), "site = b:")
})

test_that("grouped dawn checks use each group's daily minimum", {
    dawn <- sun_rise_set(as.Date("2021-06-21"), -27.5, 153,
                         timezone = "Australia/Brisbane", angle = 12)
    weather <- data.frame(
        site = rep(c("a", "b"), each = 3),
        timestamp = rep(dawn + c(0, 900, 1800), 2),
        temperature = c(1, 2, 3, 12, 11, 10)
    )
    grouped <- dplyr::group_by(weather, site)
    result <- check_sub_daily_temperature(
        grouped, latitude = -27.5, longitude = 153, sunrise_tolerance = 1
    )
    expect_match(result, "site = b: 1 daily temperature minima away from nautical dawn")
    expect_false(grepl("site = a", result))
})

test_that("coordinate columns are evaluated separately for each group", {
    dawn_a <- sun_rise_set(as.Date("2021-06-21"), -27.5, 153,
                           timezone = "UTC", angle = 12)
    dawn_b <- sun_rise_set(as.Date("2021-06-21"), 0, 100,
                           timezone = "UTC", angle = 12)
    weather <- data.frame(
        site = rep(c("a", "b"), each = 3),
        timestamp = c(dawn_a + 0:2 * 900, dawn_b + 0:2 * 900),
        temperature = rep(c(10, 11, 12), 2),
        site_latitude = rep(c(-27.5, 0), each = 3),
        site_longitude = rep(c(153, 100), each = 3)
    )
    grouped <- dplyr::group_by(weather, site)

    expect_true(check_sub_daily(grouped, latitude = site_latitude,
                                longitude = site_longitude, sunrise_tolerance = 1))
    expect_true(check_sub_daily_temperature(grouped, latitude = site_latitude,
                                            longitude = site_longitude, sunrise_tolerance = 1))
    expect_identical(assert_sub_daily(grouped, latitude = site_latitude,
                                     longitude = site_longitude, sunrise_tolerance = 1), grouped)
    expect_identical(assert_sub_daily_temperature(
        grouped, latitude = site_latitude, longitude = site_longitude, sunrise_tolerance = 1
    ), grouped)
    expect_true(check_sub_daily(weather[1:3, ], latitude = site_latitude,
                                longitude = site_longitude, sunrise_tolerance = 1))

    grouped$site_latitude[2] <- -28
    expect_error(assert_sub_daily(grouped, latitude = site_latitude,
                                  longitude = site_longitude), "one unique value")
    grouped$site_latitude[2] <- NA_real_
    expect_error(check_sub_daily_temperature(grouped, latitude = site_latitude,
                                              longitude = site_longitude))
    expect_error(check_sub_daily(grouped, latitude = site_latitude), "supplied together")

    grouped$site_latitude[2] <- -27.5
    grouped$site_longitude[5] <- 101
    expect_error(assert_sub_daily_temperature(grouped, latitude = site_latitude,
                                              longitude = site_longitude), "one unique value")
})

test_that("coordinate expressions retain support for external numeric values", {
    dawn <- sun_rise_set(as.Date("2021-06-21"), -27.5, 153,
                         timezone = "UTC", angle = 12)
    weather <- data.frame(timestamp = dawn + 0:2 * 900, temperature = c(10, 11, 12),
                          latitude_value = 0)
    latitude_value <- rep(-27.5, 3)
    longitude_value <- 153

    expect_true(check_sub_daily(weather, latitude = .env$latitude_value,
                                longitude = longitude_value, sunrise_tolerance = 1))
    expect_true(assert_sub_daily_temperature(
        weather, latitude = .env$latitude_value, longitude = longitude_value,
        sunrise_tolerance = 1
    ) |> identical(weather))
    expect_error(check_sub_daily(weather, latitude = missing_coordinate, longitude = 153),
                 "missing_coordinate")
})

test_that("grouped and ungrouped checks use the same issue checks", {
    times <- as.POSIXct("2021-06-21", tz = "UTC") + c(0, 900, 900)
    weather <- data.frame(timestamp = times, temperature = c(10, NA, 100))
    expected <- paste(
        "2 rows with duplicate timestamps", "1 missing temperature values",
        "1 temperatures outside the allowed range", sep = "; "
    )
    expect_identical(check_sub_daily(weather, temperature_range = c(0, 50)), expected)

    grouped <- dplyr::group_by(
        dplyr::mutate(weather, site = "a"), site
    )
    expect_identical(check_sub_daily(grouped, temperature_range = c(0, 50)),
                     paste0("site = a: ", expected))
    grouped$timestamp[1] <- as.POSIXct(NA, tz = "UTC")
    expect_identical(check_sub_daily(grouped),
                     "site = a: timestamp must contain non-missing, finite POSIXct values")
})

test_that("timestamp checking uses inclusive interval bounds", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    weather <- data.frame(timestamp = start + c(0, 600, 1800))
    expect_true(check_sub_daily_times(weather))
    expect_true(check_sub_daily_times(weather[3:1, , drop = FALSE]))

    for (interval in c(599, 1201)) {
        bad <- data.frame(timestamp = start + c(0, interval))
        expect_match(check_sub_daily_times(bad), "unexpected sampling intervals")
        expect_error(assert_sub_daily_times(bad), "unexpected sampling intervals")
    }
    expect_true(check_sub_daily_times(weather[1:2, , drop = FALSE], sampling_interval = 600))
    expect_match(check_sub_daily_times(weather[1:2, , drop = FALSE], sampling_interval = 900),
                 "unexpected sampling intervals")
    expect_true(check_sub_daily_times(weather, sampling_interval = c(500, 1300)))
})

test_that("combined checking reports timestamp and temperature issues", {
    start <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane")
    weather <- data.frame(timestamp = start + c(0, 900, 900, 2700),
                          temperature = c(10, NA, 12, 100))
    original <- weather
    result <- check_sub_daily(weather, temperature_range = c(-50, 60))
    expect_match(result, "duplicate timestamps")
    expect_match(result, "unexpected sampling intervals")
    expect_match(result, "missing temperature")
    expect_match(result, "outside the allowed range")
    expect_identical(weather, original)
    expect_error(assert_sub_daily(weather, temperature_range = c(-50, 60)),
                 "duplicate timestamps")

    expect_true(check_sub_daily_temperature(
        transform(weather, temperature = c(10, 11, 12, 13))
    ))
    expect_match(check_sub_daily_times(weather), "duplicate timestamps")
})

test_that("temperature changes use only eligible observation pairs", {
    start <- as.POSIXct("2021-06-21", tz = "UTC")
    weather <- data.frame(timestamp = start + c(0, 600, 1800, 3600, 4200),
                          temperature = c(10, 12, 18, 50, 51))
    result <- check_sub_daily_temperature(weather, slope_limit = 0.003,
                                          curvature_limit = 0.001)
    expect_match(result, "2 temperature slopes")
    expect_match(result, "1 temperature curvatures")
    expect_match(check_sub_daily(weather, slope_limit = 0.003),
                 "unexpected sampling intervals")

    weather <- data.frame(timestamp = start + c(0, 900, 1800),
                          temperature = c(10, NA, 100))
    result <- check_sub_daily_temperature(weather, slope_limit = 0)
    expect_match(result, "missing temperature")
    expect_false(grepl("slopes", result))
    weather <- data.frame(timestamp = start + c(0, 900, 900, 1800),
                          temperature = c(10, 20, 21, 100))
    expect_true(check_sub_daily_temperature(weather, slope_limit = 0))
    expect_error(assert_sub_daily_temperature(weather, temperature_range = c(0, 50)),
                 "outside the allowed range")
})

test_that("temperature checking optionally compares minima with nautical dawn", {
    dawn <- sun_rise_set(as.Date("2021-06-21"), -27.5, 153,
                         timezone = "Australia/Brisbane", angle = 12)
    weather <- data.frame(timestamp = dawn + c(0, 900, 1800),
                          temperature = c(10, 11, 12))
    expect_true(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 1
    ))
    weather$temperature <- c(12, 11, 10)
    expect_match(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 1
    ), "nautical dawn")
    expect_error(assert_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 1
    ), "nautical dawn")
    weather$temperature <- c(10, 11, 10)
    expect_true(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 1
    ))
})

test_that("sub-daily checking distinguishes invalid data and configuration", {
    weather <- data.frame(timestamp = as.POSIXct("2021-06-21", tz = "UTC"),
                          temperature = 10)
    expect_match(check_sub_daily_times(data.frame()), "non-empty data frame")
    expect_error(check_sub_daily_times(weather, timestamp = missing_column))
    expect_error(check_sub_daily(weather, timestamp = timestamp, temperature = timestamp),
                 "different column")
    for (interval in list(0, c(1200, 600), c(600, NA), c(600, 86400))) {
        expect_error(check_sub_daily_times(weather, sampling_interval = interval),
                     "sampling_interval")
    }
    expect_error(check_sub_daily_temperature(weather, temperature_range = c(10, 0)),
                 "ordered")
    expect_error(check_sub_daily_temperature(weather, slope_limit = -1), "non-negative")
    expect_error(check_sub_daily_temperature(weather, latitude = -27.5),
                 "supplied together")

    weather$timestamp <- as.Date(weather$timestamp)
    expect_match(check_sub_daily_times(weather), "POSIXct")
    expect_error(assert_sub_daily_times(weather), "POSIXct")
    weather$timestamp <- as.POSIXct("2021-06-21", tz = "UTC")
    weather$temperature <- Inf
    expect_match(check_sub_daily_temperature(weather), "finite")
    expect_error(assert_sub_daily_temperature(weather), "finite")
})
