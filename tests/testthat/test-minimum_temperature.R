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


test_that("sub-daily temperature with real example", {
    sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
    skip_if_not(file.exists(sub_daily))
    weather <- read.csv(sub_daily)
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
    library(tidyverse)
    min_temp2 <- weather |>
        mutate(Date = as.Date(timestamp)) |>
        group_by(Date) |>
        slice_min(temperature, with_ties = FALSE) |>
        ungroup()
    expect_warning(min_temp <- minimum_temperature(weather), "differ by more")
    expect_warning(
        min_temp <- minimum_temperature(
            weather, 
            latitude = -35.1583, 
            longitude = 147.4575,
            max_lag = 5)
    )
    expect_equal(nrow(min_temp), 4)
    mint <- min_temp |>
        select(timestamp, temperature) |>
        mutate(Method = "New") |>
        bind_rows(
            min_temp2 |>
                select(timestamp, temperature) |>
                mutate(Method = "Old") 
        )
    p <- weather |>
        ggplot() +
        geom_line(aes(x = timestamp, y = temperature),color = "gray") +
        geom_point(aes(x = timestamp, y = temperature, color = Method, shape = Method), 
            data = mint, size = 4) +
        labs(
            x = "Timestamp",
            y = "Temperature (°C)"
        ) +
        scale_shape_manual(values = c("New" = 25, "Old" = 24)) +
        theme_bw() +
        theme(legend.position = "inside",
            legend.position.inside = c(0.8, 0.8))
    png("plot.png", width = 2000, height = 1000, res = 300)
    print(p)
    dev.off()
})
