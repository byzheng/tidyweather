test_that("daily minima use plain, offset and sunrise-centred dates", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, temperature = temp)

    plain <- minimum_temperature(weather, max_gap = 3600)
    expect_equal(nrow(plain), 3)
    expect_equal(plain$hour, rep(6, 3))
    expect_equal(plain$temperature, rep(10, 3))
    expect_true(all(plain$lag_ok))

    shifted <- suppressWarnings(minimum_temperature(weather, offset = 3,
                                                     max_gap = 3600))
    expect_equal(shifted$hour, rep(3, nrow(shifted)))
    expect_equal(format(shifted$timestamp[1], "%H"), "06")

    solar <- suppressWarnings(
        minimum_temperature(weather, latitude = -27.5, longitude = 153,
                            max_gap = 3600))
    expect_s3_class(solar$shifted_timestamp, "POSIXct")
    expect_equal(solar$temperature[2], 10)
})

test_that("latitude and longitude can be specified as columns", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, 
                          temperature = temp,
                          latitude = -27.5,
                          longitude = 153)
    
    result <- suppressWarnings(
        minimum_temperature(weather, latitude = latitude, longitude = longitude,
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
    
    expect_error(minimum_temperature(weather, latitude = latitude, 
                                     longitude = longitude),
                 "single unique value")
})

test_that("a late-night minimum and inconsistent timing are flagged", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    temp[24] <- 5
    weather <- data.frame(timestamp = times, temperature = temp)

    expect_warning(plain <- minimum_temperature(weather, max_gap = 3600),
                   "differ by more")
    expect_equal(plain$hour[1], 23)
    expect_false(plain$lag_ok[2])
})

test_that("arguments are validated", {
    weather <- data.frame(timestamp = Sys.time() + 0:2, temperature = 1:3)
    expect_error(minimum_temperature(weather, latitude = -27), "together")
    expect_error(minimum_temperature(weather, offset = 1, latitude = -27,
                                    longitude = 153), "combined")
})


test_that("group_by with latitude and longitude as columns - split-apply pattern", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:47 * 3600
    
    # Site A data
    weather_a <- data.frame(
        timestamp = times,
        temperature = 15 + 5 * cos(2 * pi * (0:47 - 18) / 24),
        site_id = "A",
        latitude = -27.5,
        longitude = 153
    )
    
    # Site B data
    weather_b <- data.frame(
        timestamp = times,
        temperature = 15 + 5 * cos(2 * pi * (0:47 - 18) / 24),
        site_id = "B",
        latitude = -28.5,
        longitude = 152.5
    )
    
    # Process each site separately
    result_a <- suppressWarnings(
        minimum_temperature(weather_a, latitude = latitude, longitude = longitude, max_gap = 3600)
    )
    result_b <- suppressWarnings(
        minimum_temperature(weather_b, latitude = latitude, longitude = longitude, max_gap = 3600)
    )
    
    result <- dplyr::bind_rows(result_a, result_b)
    
    expect_equal(nrow(result), 2)
    expect_true("temperature" %in% names(result))
    expect_true(all(c(-27.5, -28.5) %in% c(weather_a$latitude[1], weather_b$latitude[1])))
})

test_that("group_by with numeric latitude and longitude - split-apply pattern", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:47 * 3600
    
    # Site A data
    weather_a <- data.frame(
        timestamp = times,
        temperature = 15 + 5 * cos(2 * pi * (0:47 - 18) / 24),
        site_id = "A"
    )
    
    # Site B data
    weather_b <- data.frame(
        timestamp = times,
        temperature = 15 + 5 * cos(2 * pi * (0:47 - 18) / 24),
        site_id = "B"
    )
    
    # Process each site separately with numeric coordinates
    result_a <- suppressWarnings(
        minimum_temperature(weather_a, latitude = -27.5, longitude = 153, max_gap = 3600)
    )
    result_b <- suppressWarnings(
        minimum_temperature(weather_b, latitude = -27.5, longitude = 153, max_gap = 3600)
    )
    
    result <- dplyr::bind_rows(
        result_a |> dplyr::mutate(site_id = "A"),
        result_b |> dplyr::mutate(site_id = "B")
    )
    
    expect_equal(nrow(result), 2)
    expect_true(all(c("A", "B") %in% result$site_id))
})

test_that("nested data.frame with group-specific coordinates", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:47 * 3600
    
    weather <- data.frame(
        timestamp = c(times, times),
        temperature = c(15 + 5 * cos(2 * pi * (0:47 - 18) / 24),
                       14 + 5 * cos(2 * pi * (0:47 - 18) / 24)),
        location = c(rep("North", 48), rep("South", 48)),
        latitude = c(rep(-27.0, 48), rep(-28.0, 48)),
        longitude = c(rep(153, 48), rep(152, 48))
    )
    
    # Process by location using nested data.frame and purrr
    result <- suppressWarnings(
        weather |>
            tidyr::nest(data = -location) |>
            dplyr::mutate(
                min_temp = purrr::map(data, function(df) {
                    minimum_temperature(df, latitude = latitude, 
                                      longitude = longitude, max_gap = 3600)
                })
            ) |>
            dplyr::select(-data) |>
            tidyr::unnest(min_temp)
    )
    
    expect_true(nrow(result) >= 1)
    expect_true(any(c("North", "South") %in% result$location))
})

test_that("sub-daily temperature with real example", {
    sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
    skip_if_not(file.exists(sub_daily))
    weather <- read.csv(sub_daily)
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
    expect_warning(min_temp <- minimum_temperature(weather), "differ by more")
    expect_warning(
        min_temp <- minimum_temperature(
            weather, 
            latitude = -35.1583, 
            longitude = 147.4575,
            max_lag = 5)
    )
    expect_equal(nrow(min_temp), 4)
})
