#' Daily minimum and maximum temperatures from sub-daily records
#'
#' Calculate daily minimum and maximum temperatures using
#' [minimum_temperature()] and [maximum_temperature()]. Dates where only one
#' extreme is available are retained with `NA` for the unavailable value. Both
#' extrema use the same solar-aligned day boundaries.
#'
#' @param data A non-empty data frame containing timestamps and temperatures.
#'   For grouped input, grouping columns are retained and calculations are
#'   performed separately for each group.
#' @param timestamp,temperature <[`tidy-select`][dplyr::dplyr_tidy_select]>
#'   Required. Columns containing `POSIXct` timestamps and numeric
#'   temperatures. Each must identify exactly one column.
#' @param latitude,longitude Required site coordinates in degrees, given as a
#'   column name or a number. Each must resolve to one finite value per group.
#' @param max_lag,max_gap,... Arguments forwarded to both
#'   [minimum_temperature()] and [maximum_temperature()].
#'
#' @return A tibble containing the key columns (grouping columns, if any, and
#'   the timezone-independent solar `date`), `mint`, and `maxt`. Dates with an
#'   unavailable extreme have `NA` for that value.
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
#' weather <- data.frame(
#'     timestamp = times,
#'     temperature = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
#' )
#' daily_temperature(
#'     weather, timestamp, temperature, latitude = -27.5, longitude = 153,
#'     max_gap = 3600
#' )
#' sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
#' if (file.exists(sub_daily)) {
#'     library(ggplot2)
#'     weather <- read.csv(sub_daily)
#'     weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
#'     daily <- daily_temperature(
#'         weather, timestamp, temperature,
#'         latitude = -35.1583, longitude = 147.4575, max_gap = 3600
#'     )
#'     weather |>
#'        ggplot() +
#'        geom_line(aes(x = timestamp, y = temperature),color = "gray") +
#'        geom_hline(aes(yintercept = mint), 
#'            data = daily, size = 4, color = "blue") +
#'        geom_hline(aes(yintercept = maxt), 
#'            data = daily, size = 4, color = "red") +
#'        labs(
#'            x = "Timestamp",
#'            y = "Temperature (°C)"
#'        ) +
#'        scale_shape_manual(values = c("New" = 25, "Old" = 24)) +
#'        theme_bw() +
#'        theme(legend.position = "inside",
#'            legend.position.inside = c(0.8, 0.8))
#' }
#' @export
daily_temperature <- function(data, timestamp, temperature, latitude, longitude,
                              max_lag = 3, max_gap = 1200, ...) {
    timestamp_quo <- rlang::enquo(timestamp)
    temperature_quo <- rlang::enquo(temperature)
    latitude_quo <- rlang::enquo(latitude)
    longitude_quo <- rlang::enquo(longitude)
    if (rlang::quo_is_missing(latitude_quo) ||
        rlang::quo_is_missing(longitude_quo) ||
        rlang::quo_is_null(latitude_quo) ||
        rlang::quo_is_null(longitude_quo)) {
        stop("latitude and longitude must be specified")
    }

    minima <- minimum_temperature(
        data, timestamp = !!timestamp_quo, temperature = !!temperature_quo,
        latitude = !!latitude_quo, longitude = !!longitude_quo,
        max_lag = max_lag, max_gap = max_gap, ...
    )
    maxima <- maximum_temperature(
        data, timestamp = !!timestamp_quo, temperature = !!temperature_quo,
        latitude = !!latitude_quo, longitude = !!longitude_quo,
        max_lag = max_lag, max_gap = max_gap, ...
    )

    group_columns <- dplyr::group_vars(data)
    keys <- c(group_columns, "date")
    minima <- dplyr::select(minima, dplyr::all_of(keys), mint = temperature)
    maxima <- dplyr::select(maxima, dplyr::all_of(keys), maxt = temperature)
    dplyr::full_join(minima, maxima, by = keys)
}
