# Daily minimum and maximum temperatures from sub-daily records

Convert sub-daily temperatures into daily minimum and maximum
temperatures using
[`minimum_temperature()`](https://tidyweather.bangyou.me/reference/minimum_temperature.md)
and
[`maximum_temperature()`](https://tidyweather.bangyou.me/reference/maximum_temperature.md).
Dates where only one extreme is available are retained with `NA` for the
unavailable value.

## Usage

``` r
daily_temperature(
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

  Additional arguments passed to
  [`minimum_temperature()`](https://tidyweather.bangyou.me/reference/minimum_temperature.md)
  and
  [`maximum_temperature()`](https://tidyweather.bangyou.me/reference/maximum_temperature.md)
  (e.g. `max_gap`).

## Value

A tibble containing the key columns (grouping columns, if any, and
`date`), `mint`, and `maxt`. Dates with an unavailable extreme have `NA`
for that value.

## See also

[`minimum_temperature()`](https://tidyweather.bangyou.me/reference/minimum_temperature.md),
[`maximum_temperature()`](https://tidyweather.bangyou.me/reference/maximum_temperature.md)

## Examples

``` r
times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
weather <- data.frame(
    timestamp = times,
    temperature = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24)
)
daily_temperature(
    weather, timestamp, temperature, latitude = -27.5, longitude = 153,
    max_gap = 3600
)
#> Warning: incomplete 9 am windows omitted (window start dates): 2021-06-20, 2021-06-23
#> Warning: incomplete 9 am windows omitted (window start dates): 2021-06-20, 2021-06-23
#> # A tibble: 3 × 3
#>   date        mint  maxt
#>   <date>     <dbl> <dbl>
#> 1 2021-06-21    NA    20
#> 2 2021-06-22    10    20
#> 3 2021-06-23    10    NA

sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
weather <- read.csv(sub_daily) |>
  dplyr::mutate(timestamp = as.POSIXct(timestamp, 
       tz = "Australia/Brisbane"))
weather |>
    daily_temperature( 
        timestamp = timestamp, 
        temperature = temperature, 
        latitude = -35.1583, 
        longitude = 147.4575
    )
#> Warning: incomplete 9 am windows omitted (window start dates): 2025-05-25, 2025-05-30
#> Warning: incomplete 9 am windows omitted (window start dates): 2025-05-25, 2025-05-30
#> # A tibble: 5 × 3
#>   date        mint  maxt
#>   <date>     <dbl> <dbl>
#> 1 2025-05-26 NA     21.8
#> 2 2025-05-27  7.35  16.1
#> 3 2025-05-28  6.48  13.5
#> 4 2025-05-29  6.88  15.6
#> 5 2025-05-30  2.73  NA  
```
