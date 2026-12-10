frost_series <- function() {
    hours <- 0:120
    data.frame(timestamp = as.POSIXct("2021-06-20", tz = "UTC") + hours * 3600,
               temperature = rep(2, length(hours)))
}

test_that("frost calculations use observed intervals and the threshold", {
    weather <- frost_series()
    weather$temperature[24:26] <- c(-2, -1, 0)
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

test_that("sunrise windows include the previous evening and stop after six hours", {
    date <- as.Date("2021-06-21")
    sunrise <- sun_rise_set(date, -27.5, 153, timezone = "Australia/Brisbane",
                            angle = 0.833, flag = "rise")
    intervals <- -144:288
    weather <- data.frame(timestamp = sunrise + intervals * 900 + 300,
                          temperature = 2)
    weather$temperature[intervals %in% c(-49, 23, 28:31)] <- -2
    result <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 900))
    total <- suppressWarnings(frost_sum(
        weather, timestamp, temperature, -27.5, 153, max_gap = 900))
    expect_equal(result$frost_duration[result$date == date], 0.25,
                 tolerance = 1e-6)
    expect_equal(total$frost_sum[total$date == date], 0.5 / 24,
                 tolerance = 1e-6)
    expect_equal(sum(result$frost_duration), 0.25, tolerance = 1e-6)
})

test_that("the sunrise date is local at different Australian longitudes", {
    sites <- data.frame(
        latitude = c(-31.95, -34.93, -37.81),
        longitude = c(115.86, 138.6, 144.96),
        timezone = c("Australia/Perth", "Australia/Adelaide", "Australia/Melbourne")
    )
    for (date in as.Date(c("2021-06-21", "2021-12-21"))) {
        date <- as.Date(date, origin = "1970-01-01")
        for (i in seq_len(nrow(sites))) {
            sunrise <- sun_rise_set(date, sites$latitude[i], sites$longitude[i],
                                    timezone = sites$timezone[i],
                                    angle = 0.833, flag = "rise")
            intervals <- -144:288
            weather <- data.frame(timestamp = sunrise + intervals * 900,
                                  temperature = 2)
            weather$temperature[intervals %in% -40:-37] <- -1
            result <- suppressWarnings(frost_duration(
                weather, timestamp, temperature, sites$latitude[i],
                sites$longitude[i], max_gap = 900))
            expect_equal(result$frost_duration[result$date == date], 1,
                         tolerance = 1e-6)
            expect_equal(sum(result$frost_duration), 1, tolerance = 1e-6)
        }
    }
})

test_that("irregular observation intervals weight frost without interpolation", {
    weather <- frost_series()
    weather$timestamp[26] <- weather$timestamp[26] + 1800
    weather$temperature[25:26] <- c(-2, -4)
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
    result <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600))
    missing_day <- as.Date("2021-06-22")
    expect_false(missing_day %in% result$date)
    expect_true(nrow(result) > 0)
    accepted <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 7200))
    expect_true(missing_day %in% accepted$date)
    expect_equal(accepted$frost_duration, rep(0, nrow(accepted)))
})

test_that("daily maxima are checked and unavailable maxima omit a window", {
    weather <- frost_series()
    weather$temperature <- -1
    expect_error(suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600)),
        "daily maximum temperature is below")
    expect_error(suppressWarnings(frost_sum(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600)),
        "daily maximum temperature is below")

    weather$temperature <- 0
    equal <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600))
    expect_true(nrow(equal) > 0)
    expect_equal(equal$frost_duration, rep(0, nrow(equal)))

    weather$temperature <- 2
    weather$temperature[which(weather$timestamp ==
        as.POSIXct("2021-06-23 06:00:00", tz = "UTC"))] <- NA_real_
    result <- suppressWarnings(frost_duration(
        weather, timestamp, temperature, -27.5, 153, max_gap = 3600))
    expect_false(as.Date("2021-06-23") %in% result$date)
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




test_that("sub-daily temperature with real example with regular intervals", {
    sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
    skip_if_not(file.exists(sub_daily))
    weather <- read.csv(sub_daily)
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
    ir_regular <- function(x, y, interval = "15 min") {
        if (length(x) != length(y)) {
            stop("Require the same length for x and y")
        }
        x_out <- seq(from = min(x, na.rm = TRUE), to = max(x, na.rm = TRUE), by = interval)
        y_out <- spline(x, y, xout = x_out)
        return(data.frame(x = x_out, y = y_out$y))
    }
    weather <- ir_regular(weather$timestamp, weather$temperature)
    names(weather) <- c("timestamp", "temperature")
    expect_warning(expect_warning(
        duration <- frost_duration(
            weather, timestamp, temperature,
            latitude = -35.1583, 
            longitude = 147.4575,
            threshold = 8,
            max_gap = 3600)
    ))
    expect_warning(expect_warning(
        total <- frost_sum(
            weather, timestamp, temperature,
            latitude = -35.1583, 
            longitude = 147.4575,
            threshold = 8,
            max_gap = 3600)
    ))
    expect_equal(nrow(duration), 4)
    manual <- weather |>
        dplyr::mutate(
            frost = ifelse(temperature < 8, 8 - temperature, 0),
            interval = c(NA, diff(as.numeric(timestamp)))
        ) |>
        dplyr::mutate(
            timestamp = timestamp + 6.6 * 3600,
            date = as.Date(timestamp, tz = "Australia/Brisbane")
        ) |>
        dplyr::group_by(date) |>
        dplyr::filter(temperature < 8) |>
        dplyr::summarise(
            daily_duration = sum(interval, na.rm = TRUE) / 3600,
            daily_sum = sum(frost * interval, na.rm = TRUE) / 86400
        )
    expect_equal(manual$date[1:3], total$date[1:3])
    expect_equal(manual$daily_duration[1:3], duration$frost_duration[1:3], tolerance = 1e-6)
    expect_equal(manual$daily_sum[1:3], total$frost_sum[1:3], tolerance = 1e-6)
    expect_equal(manual$date[4], as.Date("2025-05-29"))
    expect_equal(manual$daily_duration[4], 4)
    expect_equal(duration$frost_duration[4], 3)
    expect_equal(manual$daily_sum[4], 0.068283395, tolerance = 1e-6)
    expect_equal(total$frost_sum[4], 0.057242649, tolerance = 1e-6)
})



test_that("sub-daily temperature with real example irregular interval", {
    sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
    skip_if_not(file.exists(sub_daily))
    weather <- read.csv(sub_daily)
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
    expect_warning(expect_warning(
        duration <- frost_duration(
            weather, timestamp, temperature,
            latitude = -35.1583, 
            longitude = 147.4575,
            threshold = 8,
            max_gap = 3600)
    ))
    expect_warning(expect_warning(
        total <- frost_sum(
            weather, timestamp, temperature,
            latitude = -35.1583, 
            longitude = 147.4575,
            threshold = 8,
            max_gap = 3600)
    ))
    expect_equal(nrow(duration), 4)
    # Each temperature applies from its timestamp until the next observation.
    intervals <- weather |>
        dplyr::arrange(timestamp) |>
        dplyr::mutate(
            end = dplyr::lead(timestamp),
            frost = 8 - temperature
        ) |>
        dplyr::filter(!is.na(end), temperature < 8)

    manual <- lapply(duration$date, function(date) {
        sunrise <- sun_rise_set(
            date, latitude = -35.1583, longitude = 147.4575,
            timezone = "Australia/Brisbane", angle = 0.833
        )
        # Count only the part of each interval within this sunrise window.
        seconds <- pmax(
            0,
            pmin(as.numeric(intervals$end), as.numeric(sunrise + 6 * 3600)) -
                pmax(as.numeric(intervals$timestamp), as.numeric(sunrise - 12 * 3600))
        )
        tibble::tibble(
            date = date,
            daily_duration = sum(seconds) / 3600,
            daily_sum = sum(intervals$frost * seconds) / 86400
        )
    }) |>
        dplyr::bind_rows()
    expect_equal(manual$date, total$date)
    expect_equal(manual$daily_duration, duration$frost_duration, tolerance = 1e-6)
    expect_equal(manual$daily_sum, total$frost_sum, tolerance = 1e-6)
})
