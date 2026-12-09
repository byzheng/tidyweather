#' Daily maximum temperature from sub-daily records
#'
#' Calculate daily maximum temperatures with the chosen algorithm. Currently
#' only the Bureau of Meteorology (BoM) and SILO convention is available; see
#' [maximum_temperature_bom()] for its definition.
#'
#' @inheritParams minimum_temperature
#' @param method Algorithm used to calculate the minimum. Currently only
#'   `"bom"` (see [minimum_temperature_bom()]).
#' @param ... Additional arguments passed to the chosen method.
#' @inherit maximum_temperature_bom return
#' @seealso [minimum_temperature()], [daily_temperature()]
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
#' weather <- data.frame(timestamp = times,
#'                       temperature = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24))
#' maximum_temperature(weather, timestamp, temperature,
#'                     latitude = -27.5, longitude = 153, max_gap = 3600)
#' # Test for a sub-daily weather dataset
#' sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
#' weather <- read.csv(sub_daily) |>
#'   dplyr::mutate(timestamp = as.POSIXct(timestamp, 
#'        tz = "Australia/Brisbane"))
#' maxt <- maximum_temperature(
#'     weather, timestamp, temperature,
#'     latitude = -35.1583, longitude = 147.4575, max_gap = 3600
#' )
#' weather |>
#'     ggplot2::ggplot() +
#'     ggplot2::geom_line(ggplot2::aes(x = timestamp, y = temperature),color = "gray") +
#'     ggplot2::geom_point(ggplot2::aes(x = timestamp, y = temperature), 
#'         data = maxt, size = 4) +
#'     ggplot2::labs(
#'         x = "Timestamp",
#'         y = "Temperature (°C)"
#'     ) +
#'     ggplot2::scale_shape_manual(values = c("New" = 25, "Old" = 24)) +
#'     ggplot2::theme_bw() +
#'     ggplot2::theme(legend.position = "inside",
#'         legend.position.inside = c(0.8, 0.8))
#' @export
maximum_temperature <- function(data, timestamp, temperature,
                                latitude, longitude, method = "bom", ...) {
    method <- match.arg(method, "bom")
    maximum_temperature_bom(
        data, timestamp = !!rlang::enquo(timestamp),
        temperature = !!rlang::enquo(temperature),
        latitude = !!rlang::enquo(latitude),
        longitude = !!rlang::enquo(longitude), ...
    )
}
