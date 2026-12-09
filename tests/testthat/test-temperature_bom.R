# Hourly data in UTC+10 standard time (no daylight saving): the temperature
# peaks at 15:00 and is lowest at 03:00. Windows start at 9 am, so 20-22 June
# are complete and the first and last windows are partial.
standard_series <- function(tz = "Etc/GMT-10", start = "2021-06-20") {
    times <- as.POSIXct(start, tz = "Etc/GMT-10") + 0:95 * 3600
    attr(times, "tzone") <- tz
    hour <- rep(0:23, 4)
    data.frame(timestamp = times,
               temperature = 15 + 5 * cos(2 * pi * (hour - 15) / 24))
}

bom_max <- function(...) {
    suppressWarnings(maximum_temperature_bom(
        ..., latitude = -27.5, longitude = 153, max_gap = 3600))
}
bom_min <- function(...) {
    suppressWarnings(minimum_temperature_bom(
        ..., latitude = -27.5, longitude = 153, max_gap = 3600))
}

test_that("maximum is labelled with the day the 9 am window starts", {
    result <- bom_max(standard_series(), timestamp, temperature)
    expect_equal(result$date, as.Date(c("2021-06-20", "2021-06-21", "2021-06-22")))
    expect_equal(result$temperature, rep(20, 3))
    expect_equal(format(result$timestamp, "%H:%M", tz = "Etc/GMT-10"),
                 rep("15:00", 3))
    expect_named(result, c("date", "temperature", "timestamp"))
})

test_that("minimum is labelled with the day of the 9 am reading", {
    result <- bom_min(standard_series(), timestamp, temperature)
    expect_equal(result$date, as.Date(c("2021-06-21", "2021-06-22", "2021-06-23")))
    expect_equal(result$temperature, rep(10, 3))
    expect_equal(format(result$timestamp, "%H:%M", tz = "Etc/GMT-10"),
                 rep("03:00", 3))
    expect_equal(as.Date(format(result$timestamp, tz = "Etc/GMT-10")),
                 result$date)
})

test_that("results do not depend on the timestamp time zone label", {
    reference <- bom_max(standard_series(), timestamp, temperature)
    reference_min <- bom_min(standard_series(), timestamp, temperature)
    # Only the tzone attribute of the returned timestamps follows the input
    same_instants <- function(x, y) {
        expect_equal(x$date, y$date)
        expect_equal(x$temperature, y$temperature)
        expect_equal(as.numeric(x$timestamp), as.numeric(y$timestamp))
    }
    for (tz in c("UTC", "America/New_York", "Australia/Sydney", "Asia/Kolkata")) {
        series <- standard_series(tz)
        same_instants(bom_max(series, timestamp, temperature), reference)
        same_instants(bom_min(series, timestamp, temperature), reference_min)
    }
    # Daylight saving in Sydney (+11 in January) does not move the window
    summer <- standard_series("Australia/Sydney", start = "2021-01-20")
    result <- bom_max(summer, timestamp, temperature)
    expect_equal(result$date, as.Date(c("2021-01-20", "2021-01-21", "2021-01-22")))
    expect_equal(format(result$timestamp, "%H:%M", tz = "Etc/GMT-10"),
                 rep("15:00", 3))
})

test_that("the 9 am boundary belongs to the following window", {
    series <- standard_series()
    series$temperature <- 10
    # 08:00 on 21 June is the last hour of the window starting on 20 June
    before <- series
    before$temperature[33] <- 30
    expect_equal(before$timestamp[33],
                 as.POSIXct("2021-06-21 08:00", tz = "Etc/GMT-10"))
    result <- bom_max(before, timestamp, temperature)
    expect_equal(result$temperature[result$date == "2021-06-20"], 30)
    expect_equal(result$temperature[result$date == "2021-06-21"], 10)
    # 09:00 on 21 June starts the next window
    after <- series
    after$temperature[34] <- 30
    result <- bom_max(after, timestamp, temperature)
    expect_equal(result$temperature[result$date == "2021-06-20"], 10)
    expect_equal(result$temperature[result$date == "2021-06-21"], 30)
})

test_that("a warm night maximum stays with the previous day", {
    series <- standard_series()
    series$temperature[series$timestamp ==
                           as.POSIXct("2021-06-22 05:00", tz = "Etc/GMT-10")] <- 40
    result <- bom_max(series, timestamp, temperature)
    expect_equal(result$temperature[result$date == "2021-06-21"], 40)
    expect_equal(result$temperature[result$date == "2021-06-22"], 20)
})

test_that("incomplete windows are omitted with a warning", {
    series <- standard_series()
    # Remove 3 hours from the window starting on 21 June
    series <- series[!(series$timestamp >= as.POSIXct("2021-06-21 20:00", tz = "Etc/GMT-10") &
                       series$timestamp <= as.POSIXct("2021-06-21 22:00", tz = "Etc/GMT-10")), ]
    expect_warning(
        result <- maximum_temperature_bom(series, timestamp, temperature,
                                          latitude = -27.5, longitude = 153,
                                          max_gap = 3600),
        "incomplete 9 am windows omitted.*2021-06-21"
    )
    expect_equal(result$date, as.Date(c("2021-06-20", "2021-06-22")))
    # A larger max_gap accepts the window
    expect_warning(
        maximum_temperature_bom(series, timestamp, temperature,
                                latitude = -27.5, longitude = 153,
                                max_gap = 4 * 3600),
        "incomplete 9 am windows omitted.*2021-06-19"
    )
    result <- suppressWarnings(
        maximum_temperature_bom(series, timestamp, temperature,
                                latitude = -27.5, longitude = 153,
                                max_gap = 4 * 3600))
    expect_equal(result$date,
                 as.Date(c("2021-06-20", "2021-06-21", "2021-06-22")))
})

test_that("missing temperatures break coverage and ties use the earliest time", {
    series <- standard_series()
    series$temperature[series$timestamp ==
                           as.POSIXct("2021-06-21 12:00", tz = "Etc/GMT-10")] <- NA
    series$temperature[series$timestamp ==
                           as.POSIXct("2021-06-21 13:00", tz = "Etc/GMT-10")] <- NA
    result <- bom_max(series, timestamp, temperature)
    expect_equal(result$date, as.Date(c("2021-06-20", "2021-06-22")))

    tied <- standard_series()
    tied$temperature <- 10
    tied$temperature[c(40, 45)] <- 25
    result <- bom_max(tied, timestamp, temperature)
    expect_equal(result$timestamp[result$date == "2021-06-21"], tied$timestamp[40])
})

test_that("coordinates define the standard time of each group", {
    series <- standard_series()
    # Perth is UTC+8: the same instants fall in windows two hours later
    perth <- suppressWarnings(maximum_temperature_bom(
        series, timestamp, temperature,
        latitude = -31.95, longitude = 115.86, max_gap = 3600))
    expect_equal(format(perth$timestamp, "%H:%M", tz = "Etc/GMT-8"),
                 rep("13:00", length(perth$timestamp)))

    sites <- rbind(cbind(series, site = "bne", lat = -27.5, lon = 153),
                   cbind(series, site = "per", lat = -31.95, lon = 115.86))
    grouped <- suppressWarnings(
        sites |>
            dplyr::group_by(site) |>
            maximum_temperature_bom(timestamp, temperature,
                                    latitude = lat, longitude = lon,
                                    max_gap = 3600))
    expect_equal(grouped$site, c(rep("bne", 3), rep("per", nrow(perth))))
    expect_equal(grouped$date[grouped$site == "per"], perth$date)
})

test_that("arguments are validated", {
    series <- standard_series()
    expect_error(maximum_temperature_bom(series, timestamp, temperature,
                                         longitude = 153), "must be specified")
    expect_error(maximum_temperature_bom(series, timestamp, temperature,
                                         latitude = -27.5), "must be specified")
    expect_error(maximum_temperature_bom(series, timestamp, temperature,
                                         latitude = NULL, longitude = 153),
                 "must be specified")
    expect_error(maximum_temperature_bom(series, timestamp, temperature,
                                         latitude = 51.5, longitude = -0.1),
                 "only supported for Australia")
    expect_error(maximum_temperature_bom(series, timestamp, temperature,
                                         latitude = c(-27, -28), longitude = 153),
                 "single unique value")
    expect_error(maximum_temperature_bom(series, temperature, temperature,
                                         latitude = -27.5, longitude = 153),
                 "POSIXct")
    expect_error(maximum_temperature_bom(series, timestamp, timestamp,
                                         latitude = -27.5, longitude = 153),
                 "numeric")
    expect_error(maximum_temperature_bom(series, timestamp, temperature,
                                         latitude = -27.5, longitude = 153,
                                         max_gap = 0), "max_gap")
    expect_error(maximum_temperature_bom(series[0, ], timestamp, temperature,
                                         latitude = -27.5, longitude = 153),
                 "non-empty")
    expect_error(minimum_temperature_bom(series, c(timestamp, temperature),
                                         temperature, latitude = -27.5,
                                         longitude = 153),
                 "exactly one column")
})

test_that("minimum_temperature and maximum_temperature dispatch by method", {
    series <- standard_series()
    expect_equal(
        suppressWarnings(minimum_temperature(series, timestamp, temperature,
                                             latitude = -27.5, longitude = 153,
                                             max_gap = 3600)),
        bom_min(series, timestamp, temperature))
    expect_equal(
        suppressWarnings(maximum_temperature(series, timestamp, temperature,
                                             latitude = -27.5, longitude = 153,
                                             method = "bom", max_gap = 3600)),
        bom_max(series, timestamp, temperature))
    expect_error(minimum_temperature(series, timestamp, temperature,
                                     latitude = -27.5, longitude = 153,
                                     method = "other"), "should be")
})

test_that("daily extrema match the supplied sub-daily weather observations", {
    path <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
    expect_true(nzchar(path))
    weather <- read.csv(path)
    expect_error(
        minima <- minimum_temperature(
            weather, timestamp, temperature, latitude = -35.1583,
            longitude = 147.4575, max_gap = 3600
        ),
        "timestamp must be a POSIXct column"
    )
    expect_error(
        maxima <- maximum_temperature(
            weather, timestamp, temperature, latitude = -35.1583,
            longitude = 147.4575, max_gap = 3600
        ),
        "timestamp must be a POSIXct column"
    )
    
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")

    expect_warning(
        minima <- minimum_temperature(
            weather, timestamp, temperature, latitude = -35.1583,
            longitude = 147.4575, max_gap = 3600
        ),
        "incomplete 9 am windows omitted.*2025-05-25.*2025-05-30"
    )
    expect_equal(minima$date, as.Date(c("2025-05-27", "2025-05-28",
                                        "2025-05-29", "2025-05-30")))
    expect_equal(minima$temperature, c(7.35, 6.48, 6.88, 2.73))
    expect_equal(
        format(minima$timestamp, "%Y-%m-%d %H:%M:%S", tz = "Australia/Brisbane"),
        c("2025-05-27 00:01:40", "2025-05-28 03:38:31",
            "2025-05-29 01:29:50", "2025-05-30 01:23:06")
    )

    expect_warning(
        maxima <- maximum_temperature(
            weather, timestamp, temperature, latitude = -35.1583,
            longitude = 147.4575, max_gap = 3600
        ),
        "incomplete 9 am windows omitted.*2025-05-25.*2025-05-30"
    )
    expect_equal(maxima$date, as.Date(c("2025-05-26", "2025-05-27",
                                        "2025-05-28", "2025-05-29")))
    expect_equal(maxima$temperature, c(21.82, 16.07, 13.52, 15.57))
    expect_equal(
        format(maxima$timestamp, "%Y-%m-%d %H:%M:%S", tz = "Australia/Brisbane"),
        c("2025-05-26 10:28:29", "2025-05-27 11:43:03",
            "2025-05-29 08:47:00", "2025-05-30 08:41:28")
    )
})
