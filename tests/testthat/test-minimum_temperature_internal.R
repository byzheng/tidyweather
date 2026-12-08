test_that("daily minima use timezone-independent solar dates", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, temperature = temp)

    plain <- suppressWarnings(minimum_temperature_internal(
        weather, timestamp, temperature, latitude = -27.5, longitude = 153,
        max_gap = 3600
    ))
    expect_equal(nrow(plain), 2)
    expect_equal(as.numeric(plain$timestamp), as.numeric(times[c(7, 31)]))
    expect_equal(plain$temperature, rep(10, 2))
    expect_true(all(plain$lag_ok))

    other_timezone <- weather
    attr(other_timezone$timestamp, "tzone") <- "UTC"
    other <- suppressWarnings(minimum_temperature_internal(
        other_timezone, timestamp, temperature, latitude = -27.5,
        longitude = 153, max_gap = 3600
    ))
    expect_identical(plain$date, other$date)
    expect_equal(as.numeric(plain$timestamp), as.numeric(other$timestamp))

    expect_s3_class(plain$shifted_timestamp, "POSIXct")
})

test_that("latitude and longitude can be specified as columns", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, 
                          temperature = temp,
                          latitude = -27.5,
                          longitude = 153)
    
    result <- suppressWarnings(
        minimum_temperature_internal(weather, timestamp, temperature,
                            latitude = latitude, longitude = longitude,
                            max_gap = 3600))
    expect_s3_class(result$shifted_timestamp, "POSIXct")
    expect_equal(result$temperature[2], 10)
    expect_equal(nrow(result), 2)
})

test_that("latitude and longitude columns must contain a single unique value", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:3 * 3600
    weather <- data.frame(timestamp = times, 
                          temperature = c(15, 10, 12, 14),
                          latitude = c(-27.5, -28.5, -27.5, -28.5),
                          longitude = 153)
    
    expect_error(minimum_temperature_internal(weather, timestamp, temperature,
                                     latitude = latitude, 
                                     longitude = longitude),
                 "single unique value")
})

test_that("a late-night minimum and inconsistent timing are flagged", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    temp[24] <- 5
    weather <- data.frame(timestamp = times, temperature = temp)

    expect_warning(
        withCallingHandlers(
            plain <- minimum_temperature_internal(
                weather, timestamp, temperature, latitude = -27.5,
                longitude = 153, max_gap = 3600
            ),
            warning = function(warning) {
                if (grepl("incomplete days omitted", conditionMessage(warning))) {
                    invokeRestart("muffleWarning")
                }
            }
        ),
        "differ by more"
    )
    expect_false(all(plain$lag_ok))
})

test_that("arguments are validated", {
    weather <- data.frame(timestamp = Sys.time() + 0:2, temperature = 1:3)
    expect_error(minimum_temperature_internal(weather, timestamp, temperature),
                 "latitude and longitude must be specified")
    expect_error(minimum_temperature_internal(weather, timestamp, temperature,
                                     latitude = -27), "specified")
    expect_error(minimum_temperature_internal(
        weather, timestamp, temperature, latitude = -27, longitude = 153,
        offset = 1
    ), "unused argument")
    expect_error(minimum_temperature_internal(weather), "must be specified")
    expect_error(minimum_temperature_internal(weather, timestamp), "must be specified")
})


test_that("group_by runs per group with coordinates from columns", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(
        timestamp = rep(times, 2),
        temperature = c(temp, temp - 2),
        location = rep(c("North", "South"), each = 72),
        latitude = rep(c(-27, -28), each = 72),
        longitude = rep(c(153, 152), each = 72)
    )

    result <- suppressWarnings(
        weather |>
            dplyr::group_by(location) |>
            minimum_temperature_internal(timestamp, temperature,
                                latitude = latitude, longitude = longitude,
                                max_gap = 3600))
    expect_s3_class(result, "grouped_df")
    expect_equal(as.character(result$location), rep(c("North", "South"), each = 2))
    expect_equal(result$temperature, rep(c(10, 8), each = 2))

    # Same as running each group on its own
    south <- suppressWarnings(minimum_temperature_internal(
        weather[weather$location == "South", ], timestamp, temperature,
        latitude = -28, longitude = 152, max_gap = 3600))
    expect_equal(result$shifted_timestamp[result$location == "South"],
                south$shifted_timestamp)
})

test_that("group_by works with numeric coordinates and a grouping column", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(
        timestamp = rep(times, 2),
        temperature = c(temp, temp),
        site = rep(c("A", "B"), each = 72),
        latitude = rep(c(-27, -28), each = 72),
        longitude = 153
    )
    numeric <- suppressWarnings(
        weather |>
            dplyr::group_by(site) |>
            minimum_temperature_internal(timestamp, temperature,
                                latitude = -27.5, longitude = 153,
                                max_gap = 3600))
    expect_equal(nrow(numeric), 4)

    # A grouping column can itself supply the (single) coordinate
    by_lat <- suppressWarnings(
        weather |>
            dplyr::group_by(site, latitude) |>
            minimum_temperature_internal(timestamp, temperature,
                                latitude = latitude, longitude = longitude,
                                max_gap = 3600))
    expect_equal(nrow(by_lat), 4)

    # Ungrouped data with varying coordinates is rejected
    expect_error(minimum_temperature_internal(weather, timestamp, temperature,
                                     latitude = latitude,
                                     longitude = longitude, max_gap = 3600),
                 "single unique value")
})

test_that("sub-daily temperature with real example", {
    sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
    skip_if_not(file.exists(sub_daily))
    weather <- read.csv(sub_daily)
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
    expect_warning(
        min_temp <- minimum_temperature_internal(
            weather, timestamp, temperature,
            latitude = -35.1583, 
            longitude = 147.4575,
            max_lag = 5)
    )
    expect_equal(nrow(min_temp), 4)
})
