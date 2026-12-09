# Daily minimum temperature from sub-daily records

Calculate daily minimum temperatures with the chosen algorithm.
Currently only the Bureau of Meteorology (BoM) and SILO convention is
available; see
[`minimum_temperature_bom()`](https://tidyweather.bangyou.me/reference/minimum_temperature_bom.md)
for its definition.

## Usage

``` r
minimum_temperature(
  data,
  timestamp,
  temperature,
  latitude,
  longitude,
  method = "bom",
  ...
)
```

## Arguments

- data:

  A non-empty data frame containing timestamps and temperatures. For a
  grouped data frame (see
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html))
  the calculation is done separately for each group and the grouping
  columns are kept in the result.

- timestamp, temperature:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Required. Columns containing `POSIXct` timestamps and numeric
  temperatures. Each must identify exactly one column.

- latitude, longitude:

  Required site coordinates in degrees, given as a column name or a
  number. Each must resolve to one finite value per group. They define
  the local standard time.

- method:

  Algorithm used to calculate the minimum. Currently only `"bom"` (see
  [`minimum_temperature_bom()`](https://tidyweather.bangyou.me/reference/minimum_temperature_bom.md)).

- ...:

  Additional arguments passed to the chosen method.

## Value

A tibble with one row per complete window: `date` (the day of the 9 am
reading at the end of the window), `temperature` (minimum) and
`timestamp` (original timestamp of the minimum). Ties use the earliest
timestamp. Missing temperatures are not usable observations; missing
timestamps are ignored.

## See also

[`maximum_temperature()`](https://tidyweather.bangyou.me/reference/maximum_temperature.md),
[`daily_temperature()`](https://tidyweather.bangyou.me/reference/daily_temperature.md)

## Examples

``` r
times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
weather <- data.frame(timestamp = times,
                      temperature = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24))
minimum_temperature(weather, timestamp, temperature,
                    latitude = -27.5, longitude = 153, max_gap = 3600)
#> Warning: incomplete 9 am windows omitted (window start dates): 2021-06-20, 2021-06-23
#> # A tibble: 2 × 3
#>   date       temperature timestamp          
#>   <date>           <dbl> <dttm>             
#> 1 2021-06-22          10 2021-06-22 06:00:00
#> 2 2021-06-23          10 2021-06-23 06:00:00
# Test for a sub-daily weather dataset
sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
weather <- read.csv(sub_daily) |>
  dplyr::mutate(timestamp = as.POSIXct(timestamp, 
       tz = "Australia/Brisbane"))
mint <- minimum_temperature(
    weather, timestamp, temperature,
    latitude = -35.1583, longitude = 147.4575, max_gap = 3600
)
#> Warning: incomplete 9 am windows omitted (window start dates): 2025-05-25, 2025-05-30
weather |>
    ggplot2::ggplot() +
    ggplot2::geom_line(ggplot2::aes(x = timestamp, y = temperature),color = "gray") +
    ggplot2::geom_point(ggplot2::aes(x = timestamp, y = temperature), 
        data = mint, size = 4) +
    ggplot2::labs(
        x = "Timestamp",
        y = "Temperature (°C)"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(legend.position = "inside",
        legend.position.inside = c(0.8, 0.8))
```
