#' Daily minimum temperature from sub-daily records
#'
#' Calculate daily minimum temperatures with the chosen algorithm. Currently
#' only the Bureau of Meteorology (BoM) and SILO convention is available; see
#' [minimum_temperature_bom()] for its definition.
#'
#' @inheritParams minimum_temperature_bom
#' @param method Algorithm used to calculate the minimum. Currently only
#'   `"bom"` (see [minimum_temperature_bom()]).
#' @param ... Additional arguments passed to the chosen method.
#' @inherit minimum_temperature_bom return
#' @seealso [maximum_temperature()], [daily_temperature()]
#' @examples
#' times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
#' weather <- data.frame(timestamp = times,
#'                       temperature = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24))
#' minimum_temperature(weather, timestamp, temperature,
#'                     latitude = -27.5, longitude = 153, max_gap = 3600)
#' @export
minimum_temperature <- function(data, timestamp, temperature,
                                latitude, longitude, method = "bom", ...) {
    method <- match.arg(method, "bom")
    minimum_temperature_bom(
        data, timestamp = !!rlang::enquo(timestamp),
        temperature = !!rlang::enquo(temperature),
        latitude = !!rlang::enquo(latitude),
        longitude = !!rlang::enquo(longitude), ...
    )
}
