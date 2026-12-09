# Daily maximum temperature from sub-daily records (BoM convention)

Calculate daily maximum temperatures with the Bureau of Meteorology
(BoM) convention also used by SILO: the maximum of the 24 hours from 9
am to the next 9 am in local standard time without daylight saving. The
maximum is assigned to the day before the 9 am reading, which is the day
it normally occurs.

## Usage

``` r
maximum_temperature_bom(
  data,
  timestamp,
  temperature,
  latitude,
  longitude,
  max_gap = 1200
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

- max_gap:

  Maximum gap in seconds between usable observations or between a window
  boundary and its nearest observation. Defaults to 1200 seconds (20
  minutes). Use a value appropriate for the sampling interval, for
  example 3600 for hourly data.

## Value

A tibble with one row per complete window: `date` (the day on which the
window starts at 9 am), `temperature` (maximum) and `timestamp`
(original timestamp of the maximum). Ties use the earliest timestamp.

## Details

See
[`minimum_temperature_bom()`](https://tidyweather.bangyou.me/reference/minimum_temperature_bom.md)
for how the local standard time and window completeness are determined.

## See also

[`minimum_temperature_bom()`](https://tidyweather.bangyou.me/reference/minimum_temperature_bom.md),
[`maximum_temperature()`](https://tidyweather.bangyou.me/reference/maximum_temperature.md)

## Examples

``` r
times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
weather <- data.frame(timestamp = times,
                      temperature = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24))
maximum_temperature_bom(weather, timestamp, temperature,
                        latitude = -27.5, longitude = 153, max_gap = 3600)
#> Warning: incomplete 9 am windows omitted (window start dates): 2021-06-20, 2021-06-23
#> # A tibble: 2 × 3
#>   date       temperature timestamp          
#>   <date>           <dbl> <dttm>             
#> 1 2021-06-21          20 2021-06-21 18:00:00
#> 2 2021-06-22          20 2021-06-22 18:00:00
```
