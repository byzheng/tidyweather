#' Daily minimum and maximum temperatures from sub-daily records
#'
#' Convert sub-daily temperatures into daily minimum and maximum temperatures
#' using [minimum_temperature()] and [maximum_temperature()]. Dates where only
#' one extreme is available are retained with `NA` for the unavailable value.
#'
#' @inheritParams minimum_temperature
#' @param ... Additional arguments passed to [minimum_temperature()] and
#'   [maximum_temperature()] (e.g. `max_gap`).
#'
#' @return A tibble containing the key columns (grouping columns, if any, and
#'   `date`), `mint`, and `maxt`. Dates with an unavailable extreme have `NA`
#'   for that value.
#' @seealso [minimum_temperature()], [maximum_temperature()]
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
#' 
#' sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
#' weather <- read.csv(sub_daily) |>
#'   dplyr::mutate(timestamp = as.POSIXct(timestamp, 
#'        tz = "Australia/Brisbane"))
#' weather |>
#'     daily_temperature( 
#'         timestamp = timestamp, 
#'         temperature = temperature, 
#'         latitude = -35.1583, 
#'         longitude = 147.4575
#'     )
#' @export
daily_temperature <- function(data, timestamp, temperature, latitude, longitude,
                              method = "bom", ...) {
    timestamp_quo <- rlang::enquo(timestamp)
    temperature_quo <- rlang::enquo(temperature)
    latitude_quo <- rlang::enquo(latitude)
    longitude_quo <- rlang::enquo(longitude)

    minima <- minimum_temperature(
        data, timestamp = !!timestamp_quo, temperature = !!temperature_quo,
        latitude = !!latitude_quo, longitude = !!longitude_quo,
        method = method, ...
    )
    maxima <- maximum_temperature(
        data, timestamp = !!timestamp_quo, temperature = !!temperature_quo,
        latitude = !!latitude_quo, longitude = !!longitude_quo,
        method = method, ...
    )

    group_columns <- dplyr::group_vars(data)
    keys <- c(group_columns, "date")
    minima <- dplyr::select(minima, dplyr::all_of(keys), mint = temperature)
    maxima <- dplyr::select(maxima, dplyr::all_of(keys), maxt = temperature)
    dplyr::full_join(minima, maxima, by = keys) |>
        dplyr::arrange(!!!rlang::syms(keys))
}
