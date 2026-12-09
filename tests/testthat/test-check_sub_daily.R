test_that("independent checks and assertions work in pipelines", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + c(0, 600, 1800)
    weather <- data.frame(observed_at = times, air_temp = c(10, 10.5, 11))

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

    expect_true(check_sub_daily(grouped, slope_limit = 7.2))
    expect_true(check_sub_daily_times(grouped))
    expect_true(check_sub_daily_temperature(grouped, slope_limit = 7.2))
    expect_identical(assert_sub_daily(grouped, slope_limit = 7.2), grouped)
    expect_identical(assert_sub_daily_times(grouped), grouped)
    expect_identical(assert_sub_daily_temperature(grouped, slope_limit = 7.2), grouped)

    grouped$timestamp[grouped$site == "b"] <- times + 86400
    expect_true(check_sub_daily(grouped, slope_limit = 7.2))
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

make_dawn_weather <- function(latitude, longitude, away = FALSE, tied = FALSE) {
    timezone <- "Australia/Brisbane"
    dates <- as.Date("2021-06-21") + 0:4
    timestamps <- as.POSIXct("2021-06-21", tz = timezone) + 0:(5 * 96 - 1) * 900
    dawn <- sun_rise_set(dates, latitude, longitude, timezone = timezone, angle = 0.833)
    weather <- data.frame(timestamp = timestamps, temperature = 12)
    for (event in as.numeric(dawn)) {
        nearest <- which.min(abs(as.numeric(timestamps) - event))
        minimum <- if (away) nearest + 12L else nearest
        weather$temperature[minimum] <- 10
        if (tied) weather$temperature[nearest + 12L] <- 10
    }
    weather
}

ignore_partial_days <- function(expr) {
    withCallingHandlers(expr, warning = function(w) {
        if (grepl("^incomplete days omitted:", conditionMessage(w))) {
            invokeRestart("muffleWarning")
        }
    })
}

test_that("grouped dawn checks use each group's daily minimum", {
    a <- make_dawn_weather(-27.5, 153)
    b <- make_dawn_weather(-27.5, 153, away = TRUE)
    weather <- rbind(data.frame(site = "a", a), data.frame(site = "b", b))
    grouped <- dplyr::group_by(weather, site)
    result <- ignore_partial_days(check_sub_daily_temperature(
        grouped, latitude = -27.5, longitude = 153, sunrise_tolerance = 900,
        slope_limit = NULL, curvature_limit = NULL
    ))
    expect_match(result, "site = b: 100% daily temperature minima away from sunrise")
    expect_false(grepl("site = a", result))
})

test_that("coordinate columns are evaluated separately for each group", {
    a <- make_dawn_weather(-27.5, 153)
    b <- make_dawn_weather(0, 100)
    weather <- rbind(
        data.frame(site = "a", a, site_latitude = -27.5, site_longitude = 153),
        data.frame(site = "b", b, site_latitude = 0, site_longitude = 100)
    )
    grouped <- dplyr::group_by(weather, site)

    expect_true(ignore_partial_days(check_sub_daily(grouped, latitude = site_latitude,
                                longitude = site_longitude, sunrise_tolerance = 900,
                                slope_limit = NULL, curvature_limit = NULL)))
    expect_true(ignore_partial_days(check_sub_daily_temperature(grouped, latitude = site_latitude,
                                            longitude = site_longitude, sunrise_tolerance = 900,
                                            slope_limit = NULL, curvature_limit = NULL)))
    expect_identical(ignore_partial_days(assert_sub_daily(grouped, latitude = site_latitude,
                                     longitude = site_longitude, sunrise_tolerance = 900,
                                     slope_limit = NULL, curvature_limit = NULL)), grouped)
    expect_identical(ignore_partial_days(assert_sub_daily_temperature(
        grouped, latitude = site_latitude, longitude = site_longitude, sunrise_tolerance = 900,
        slope_limit = NULL, curvature_limit = NULL
    )), grouped)
    expect_true(ignore_partial_days(check_sub_daily(weather[weather$site == "a", ],
                                latitude = site_latitude, longitude = site_longitude,
                                sunrise_tolerance = 900,
                                slope_limit = NULL, curvature_limit = NULL)))

    grouped$site_latitude[2] <- -28
    expect_error(assert_sub_daily(grouped, latitude = site_latitude,
                                  longitude = site_longitude), "one unique value")
    grouped$site_latitude[2] <- NA_real_
    expect_error(check_sub_daily_temperature(grouped, latitude = site_latitude,
                                              longitude = site_longitude))
    expect_error(check_sub_daily(grouped, latitude = site_latitude), "supplied together")

    grouped$site_latitude[2] <- -27.5
    grouped$site_longitude[which(grouped$site == "b")[2]] <- 101
    expect_error(ignore_partial_days(assert_sub_daily_temperature(
        grouped, latitude = site_latitude, longitude = site_longitude)), "one unique value")
})

test_that("coordinate expressions retain support for external numeric values", {
    weather <- make_dawn_weather(-27.5, 153)
    weather$latitude_value <- 0
    latitude_value <- rep(-27.5, nrow(weather))
    longitude_value <- 153

    expect_true(ignore_partial_days(check_sub_daily(weather, latitude = .env$latitude_value,
                                longitude = longitude_value, sunrise_tolerance = 900,
                                slope_limit = NULL, curvature_limit = NULL)))
    expect_true(ignore_partial_days(assert_sub_daily_temperature(
        weather, latitude = .env$latitude_value, longitude = longitude_value,
        sunrise_tolerance = 900, slope_limit = NULL, curvature_limit = NULL
    )) |> identical(weather))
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
    result <- check_sub_daily_temperature(weather, slope_limit = 10.8,
                                          curvature_limit = 3.6)
    expect_match(result, "2 temperature slopes")
    expect_match(result, "1 temperature curvatures")
    expect_match(check_sub_daily(weather, slope_limit = 10.8),
                 "unexpected sampling intervals")

    weather <- data.frame(timestamp = start + c(0, 900, 1800),
                          temperature = c(10, NA, 100))
    result <- check_sub_daily_temperature(weather, slope_limit = 0)
    expect_match(result, "missing temperature")
    expect_false(grepl("slopes", result))
    weather <- data.frame(timestamp = start + c(0, 900, 900, 1800),
                          temperature = c(10, 20, 21, 100))
    expect_true(check_sub_daily_temperature(weather, slope_limit = 0,
                                            temperature_range = NULL))
    expect_error(assert_sub_daily_temperature(weather, temperature_range = c(0, 50)),
                 "outside the allowed range")
})

test_that("slope and slope change limits use degrees per hour", {
    weather <- data.frame(
        timestamp = as.POSIXct("2021-06-21", tz = "UTC") + c(0, 600, 1800),
        temperature = c(10, 11, 11)
    )
    expect_true(check_sub_daily_temperature(weather, slope_limit = 6,
                                            curvature_limit = 6))
    expect_match(check_sub_daily_temperature(weather, slope_limit = 5),
                 "1 temperature slopes")
    expect_match(check_sub_daily_temperature(weather, curvature_limit = 5),
                 "1 temperature curvatures")
})

test_that("temperature range defaults to the current weather option", {
    original <- weather_options$get("quality.temperature.range")
    on.exit(weather_options$set("quality.temperature.range" = original))
    weather_options$set("quality.temperature.range" = c(-20, 10))
    weather <- data.frame(
        timestamp = as.POSIXct("2021-06-21", tz = "UTC") + c(0, 900),
        temperature = c(10, 10.1)
    )

    expect_match(check_sub_daily(weather), "outside the allowed range")
    expect_match(check_sub_daily_temperature(weather), "outside the allowed range")
    expect_error(assert_sub_daily(weather), "outside the allowed range")
    expect_error(assert_sub_daily_temperature(weather), "outside the allowed range")

    weather_options$set("quality.temperature.range" = c(-30, 50))
    expect_true(check_sub_daily(weather))
    expect_true(check_sub_daily_temperature(weather))
    expect_identical(assert_sub_daily(weather), weather)
    expect_identical(assert_sub_daily_temperature(weather), weather)

    expect_true(check_sub_daily(weather, temperature_range = NULL))
    expect_true(check_sub_daily_temperature(weather, temperature_range = NULL))
    expect_match(check_sub_daily(weather, temperature_range = c(0, 10)),
                 "outside the allowed range")
})

test_that("slope and curvature limits default to the current weather options", {
    original_slope <- weather_options$get("quality.temperature.slope_limit")
    original_curvature <- weather_options$get("quality.temperature.curvature_limit")
    on.exit(weather_options$set(
        "quality.temperature.slope_limit" = original_slope,
        "quality.temperature.curvature_limit" = original_curvature
    ))
    weather_options$set("quality.temperature.slope_limit" = 5,
                        "quality.temperature.curvature_limit" = 5)
    weather <- data.frame(
        timestamp = as.POSIXct("2021-06-21", tz = "UTC") + c(0, 600, 1800),
        temperature = c(10, 11, 11)
    )
    expect_match(check_sub_daily(weather), "temperature slopes.*temperature curvatures")
    expect_match(check_sub_daily_temperature(weather), "temperature slopes.*temperature curvatures")
    expect_error(assert_sub_daily(weather), "temperature slopes.*temperature curvatures")
    expect_error(assert_sub_daily_temperature(weather), "temperature slopes.*temperature curvatures")

    expect_true(check_sub_daily(weather, slope_limit = NULL, curvature_limit = NULL))
    expect_true(check_sub_daily_temperature(weather, slope_limit = NULL, curvature_limit = NULL))
    expect_match(check_sub_daily(weather, slope_limit = NULL), "temperature curvatures")
    expect_match(check_sub_daily_temperature(weather, curvature_limit = NULL), "temperature slopes")

    weather_options$set("quality.temperature.slope_limit" = 7,
                        "quality.temperature.curvature_limit" = 7)
    expect_true(check_sub_daily(weather))
    expect_true(check_sub_daily_temperature(weather))
    expect_identical(assert_sub_daily(weather), weather)
    expect_identical(assert_sub_daily_temperature(weather), weather)
    expect_match(check_sub_daily(weather, slope_limit = 5), "temperature slopes")
    expect_match(check_sub_daily_temperature(weather, curvature_limit = 5), "temperature curvatures")
})

test_that("temperature checking optionally compares minima with sunrise", {
    weather <- make_dawn_weather(-27.5, 153)
    expect_true(ignore_partial_days(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 900,
        slope_limit = NULL, curvature_limit = NULL
    )))
    weather <- make_dawn_weather(-27.5, 153, away = TRUE)
    expect_match(ignore_partial_days(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 900
    )), "sunrise")
    expect_error(ignore_partial_days(assert_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 900
    )), "sunrise")
    weather <- make_dawn_weather(-27.5, 153, tied = TRUE)
    expect_true(ignore_partial_days(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 900,
        slope_limit = NULL, curvature_limit = NULL
    )))
})

test_that("sunrise checks warn when fewer than three dates are available", {
    weather <- make_dawn_weather(-27.5, 153)
    weather <- weather[weather$timestamp < weather$timestamp[1] + 2 * 86400, ]
    expect_warning(
        ignore_partial_days(check_sub_daily_temperature(weather, latitude = -27.5, longitude = 153)),
        "Not enough complete days to check sunrise"
    )
})

test_that("sunrise check detects local timestamps incorrectly parsed as UTC", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") +
        0:(7 * 96 - 1) * 900
    weather <- data.frame(
        timestamp = times,
        temperature = 15 - 5 * cos(2 * pi * (0:(7 * 96 - 1) / 96 - 0.25))
    )
    expect_true(ignore_partial_days(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153
    )))
    weather$timestamp <- as.POSIXct(
        format(times, "%Y-%m-%d %H:%M:%S", tz = "Australia/Brisbane"), tz = "UTC"
    )
    expect_match(ignore_partial_days(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153
    )), "100%.*possible time-zone mismatch")
    expect_error(ignore_partial_days(assert_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153
    )), "possible time-zone mismatch")
})

test_that("sunrise check uses the configurable bad-day fraction", {
    weather <- make_dawn_weather(-27.5, 153)
    dates <- as.Date(format(weather$timestamp, "%Y-%m-%d", tz = "Australia/Brisbane"))
    for (date in as.Date(c("2021-06-22", "2021-06-23"))) {
        index <- which(dates == as.Date(date, origin = "1970-01-01") &
                       weather$temperature == 10)
        weather$temperature[index] <- 12
        weather$temperature[index + 12L] <- 10
    }
    expect_true(ignore_partial_days(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 900,
        sunrise_bad_fraction = 0.5, slope_limit = NULL, curvature_limit = NULL
    )))
    expect_match(ignore_partial_days(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 900,
        sunrise_bad_fraction = 0.49
    )), "50% daily temperature minima away from sunrise")
    expect_error(ignore_partial_days(assert_sub_daily(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 900,
        sunrise_bad_fraction = 0.49
    )), "possible time-zone mismatch")
    expect_error(check_sub_daily_temperature(weather, sunrise_bad_fraction = 1.1),
                 "sunrise_bad_fraction")
})

test_that("solar-day grouping detects a late-night minimum", {
    weather <- make_dawn_weather(-27.5, 153)
    weather$temperature[weather$temperature == 12] <- 20
    dates <- as.Date(format(weather$timestamp, "%Y-%m-%d", tz = "Australia/Brisbane"))
    target <- dates == as.Date("2021-06-22")
    weather$temperature[target] <- weather$temperature[target] + 2
    weather$temperature[target & format(weather$timestamp, "%H:%M") == "23:45"] <- 11
    expect_match(ignore_partial_days(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 900,
        sunrise_bad_fraction = 0
    )), "25% daily temperature minima away from sunrise")
})

test_that("sunrise check uses the earliest tied minimum", {
    weather <- make_dawn_weather(-27.5, 153)
    minima <- which(weather$temperature == 10)
    weather$temperature[minima - 12L] <- 10
    expect_true(ignore_partial_days(check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153, sunrise_tolerance = 900,
        slope_limit = NULL, curvature_limit = NULL
    )))
})

test_that("sunrise check warns for incomplete and missing data", {
    weather <- make_dawn_weather(-27.5, 153)
    expect_warning(check_sub_daily_temperature(weather, latitude = -27.5, longitude = 153),
                   "incomplete days omitted")
    weather$temperature <- NA_real_
    expect_warning(result <- check_sub_daily_temperature(
        weather, latitude = -27.5, longitude = 153
    ), "Not enough complete days to check sunrise")
    expect_match(result, "missing temperature")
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

