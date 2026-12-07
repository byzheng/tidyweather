test_that("daily minima use plain, offset and sunrise-centred dates", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    weather <- data.frame(timestamp = times, temperature = temp)

    plain <- minimum_temperature(weather)
    expect_equal(nrow(plain), 3)
    expect_equal(plain$hour, rep(6, 3))
    expect_equal(plain$temperature, rep(10, 3))
    expect_true(all(plain$lag_ok))

    shifted <- suppressWarnings(minimum_temperature(weather, offset = 3))
    expect_equal(shifted$hour[-1], rep(3, nrow(shifted) - 1))
    expect_equal(format(shifted$timestamp[2], "%H"), "06")

    solar <- suppressWarnings(
        minimum_temperature(weather, latitude = -27.5, longitude = 153))
    expect_s3_class(solar$shifted_timestamp, "POSIXct")
    expect_equal(solar$temperature[2], 10)
})

test_that("a late-night minimum and inconsistent timing are flagged", {
    times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
    temp <- 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
    temp[24] <- 5
    weather <- data.frame(timestamp = times, temperature = temp)

    expect_warning(plain <- minimum_temperature(weather), "differ by more")
    expect_equal(plain$hour[1], 23)
    expect_false(plain$lag_ok[2])
})

test_that("arguments are validated", {
    weather <- data.frame(timestamp = Sys.time() + 0:2, temperature = 1:3)
    expect_error(minimum_temperature(weather, latitude = -27), "together")
    expect_error(minimum_temperature(weather, offset = 1, latitude = -27,
                                    longitude = 153), "combined")
})


test_that("sub-daily temperature with real example", {
    sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
    skip_if_not(file.exists(sub_daily))
    weather <- read.csv(sub_daily)
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
    library(tidyverse)
    min_temp2 <- weather |>
        mutate(Date = as.Date(timestamp, tz = "Australia/Brisbane")) |>
        group_by(Date) |>
        slice_min(temperature, with_ties = FALSE) |>
        ungroup()
    min_temp <- minimum_temperature(weather)
weather |>
        mutate(
            Date = as.Date(timestamp, tz = "Australia/Brisbane"),
            Date2 = as.Date(timestamp)
        ) |> 
        View()
    weather |>
        ggplot() +
        geom_line(aes(x = timestamp, y = temperature)) +
        geom_point(aes(x = timestamp, y = temperature), 
            data = min_temp, color = "red", size = 4, shape = 22) +
        geom_point(aes(x = timestamp, y = temperature), 
            data = min_temp2, color = "blue", size = 4, shape = 21) +
        labs(
            x = "Timestamp",
            y = "Temperature (°C)"
        )
    expect_s3_class(min_temp, "data.frame")
    expect_true(all(c("date", "temperature", "timestamp", "shifted_timestamp",
                    "hour", "lag", "lag_ok") %in% names(min_temp)))
})
