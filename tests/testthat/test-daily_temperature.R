daily_series <- function() {
    times <- as.POSIXct("2021-06-20", tz = "Etc/GMT-10") + 0:95 * 3600
    data.frame(timestamp = times,
               temperature = 15 + 5 * cos(2 * pi * (rep(0:23, 4) - 15) / 24))
}

test_that("daily_temperature returns date, mint and maxt only", {
    result <- suppressWarnings(daily_temperature(
        daily_series(), timestamp, temperature,
        latitude = -27.5, longitude = 153, max_gap = 3600))
    expect_named(result, c("date", "mint", "maxt"))
    # Tmax comes from the window starting on the date, Tmin from the window
    # ending on it, so 20 June has no minimum and 23 June has no maximum
    expect_equal(result$date, as.Date(c("2021-06-20", "2021-06-21",
                                        "2021-06-22", "2021-06-23")))
    expect_equal(result$mint, c(NA, 10, 10, 10))
    expect_equal(result$maxt, c(20, 20, 20, NA))
})

test_that("daily_temperature keeps grouping columns and accepts column coordinates", {
    sites <- rbind(cbind(daily_series(), site = "a", lat = -27.5, lon = 153),
                   cbind(daily_series(), site = "b", lat = -31.95, lon = 115.86))
    result <- suppressWarnings(
        sites |>
            dplyr::group_by(site) |>
            daily_temperature(timestamp, temperature, latitude = lat,
                              longitude = lon, max_gap = 3600))
    expect_named(result, c("site", "date", "mint", "maxt"))
    expect_setequal(result$site, c("a", "b"))
})

test_that("daily_temperature validates its inputs", {
    expect_error(daily_temperature(daily_series(), timestamp, temperature,
                                   longitude = 153), "must be specified")
    expect_error(daily_temperature(daily_series(), timestamp, temperature,
                                   latitude = -27.5, longitude = 153,
                                   method = "other"), "should be")
})
