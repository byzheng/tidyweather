frost_series <- function() {
    hours <- 0:120
    data.frame(timestamp = as.POSIXct("2021-06-20", tz = "UTC") + hours * 3600,
               temperature = rep(2, length(hours)))
}

test_that("frost calculations use observed intervals and the threshold", {
    weather <- frost_series()
    weather$temperature[25:27] <- c(-2, -1, 0)
    duration <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600))
    total <- suppressWarnings(frost_sum(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600))
    expect_named(duration, c("date", "frost_duration"))
    expect_named(total, c("date", "frost_sum"))
    expect_equal(sum(duration$frost_duration), 2)
    expect_equal(sum(total$frost_sum), 3 / 24)
    expect_equal(duration$date[duration$frost_duration > 0], as.Date("2021-06-21"))

    custom <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153,
        threshold = 1, max_gap = 3600))
    expect_equal(sum(custom$frost_duration), 3)
})

test_that("solar midnight splits an interval and preserves elapsed time", {
    weather <- frost_series()
    solar <- center_time(weather$timestamp, to = "midday", longitude = 153)
    day <- as.Date(format(solar, "%Y-%m-%d", tz = "UTC"))
    crossing <- which(diff(as.numeric(day)) == 1)[2]
    weather$temperature[crossing] <- -4
    result <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600))
    total <- suppressWarnings(frost_sum(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600))
    expect_equal(sum(result$frost_duration), 1)
    expect_equal(sum(result$frost_duration > 0), 2)
    expect_equal(sum(total$frost_sum), 4 / 24)
})

test_that("irregular observation intervals weight frost without interpolation", {
    weather <- frost_series()
    weather$timestamp[32] <- weather$timestamp[32] + 1800
    weather$temperature[31:32] <- c(-2, -4)
    duration <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 5400))
    total <- suppressWarnings(frost_sum(
        weather, timestamp, temperature, -27.5, 153, max_gap = 5400))
    expect_equal(sum(duration$frost_duration), 2)
    expect_equal(sum(total$frost_sum), 5 / 24)
})

test_that("results use the instant and site, not the timestamp display zone", {
    weather <- frost_series()
    weather$temperature[25:27] <- -2
    other <- weather
    attr(other$timestamp, "tzone") <- "America/New_York"
    expected <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600))
    actual <- suppressWarnings(frost_duration(
        other, timestamp, temperature, -27.5, 153, max_gap = 3600))
    expect_equal(actual, expected)

    sites <- rbind(cbind(weather, site = "a", lat = -27.5, lon = 153),
                   cbind(other, site = "b", lat = -27.5, lon = 153))
    grouped <- suppressWarnings(frost_duration(
        dplyr::group_by(sites, site), timestamp, temperature,
        latitude = lat, longitude = lon, max_gap = 3600))
    expect_equal(grouped$frost_duration[grouped$site == "a"],
                 grouped$frost_duration[grouped$site == "b"])
})

test_that("incomplete days and missing observations are not silently counted", {
    weather <- frost_series()
    weather$temperature[40] <- NA_real_
    expect_warning(result <- frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600),
        "incomplete solar days omitted")
    solar <- center_time(weather$timestamp[40], to = "midday", longitude = 153)
    missing_day <- as.Date(format(solar, "%Y-%m-%d", tz = "UTC"))
    expect_false(missing_day %in% result$date)
    expect_true(nrow(result) > 0)
    expect_warning(accepted <- frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 7200),
        "incomplete solar days omitted")
    expect_true(missing_day %in% accepted$date)
    expect_equal(accepted$frost_duration, rep(0, nrow(accepted)))
})

test_that("invalid inputs and duplicate timestamps are rejected", {
    weather <- frost_series()
    expect_error(frost_sum(weather, timestamp, temperature, -27.5, 153,
                           threshold = NA_real_), "threshold")
    expect_error(frost_sum(weather, timestamp, temperature, -27.5, 153,
                           max_gap = Inf), "max_gap")
    expect_error(frost_sum(rbind(weather, weather[1, ]), timestamp, temperature,
                           -27.5, 153), "duplicates")
    expect_error(frost_sum(weather, timestamp, temperature, -27.5, 181),
                 "Longitude")
})
