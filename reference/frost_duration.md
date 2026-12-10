# Daily frost duration and sum

Calculate frost from sub-daily temperatures during the night around each
sunrise. The window runs from 12 hours before sunrise to 6 hours after
sunrise, and is labelled with the local date of that sunrise. The
conventional sunrise angle of 0.833 degrees below the horizon is used.
Sunrise dates use a fixed time zone derived from longitude,
independently of the time zone used to display the input timestamps.

## Usage

``` r
frost_duration(
  data,
  timestamp,
  temperature,
  latitude,
  longitude,
  threshold = 0,
  max_gap = 1200
)

frost_sum(
  data,
  timestamp,
  temperature,
  latitude,
  longitude,
  threshold = 0,
  max_gap = 1200
)
```

## Arguments

- data:

  A non-empty data frame, optionally grouped by site.

- timestamp, temperature:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns containing POSIXct timestamps and numeric temperatures.

- latitude, longitude:

  Site coordinates in degrees, as numbers or columns with one unique
  value per group. Both determine sunrise and the standard time used for
  daily maximum temperatures.

- threshold:

  Frost threshold in degrees Celsius. Defaults to 0; temperatures
  exactly equal to the threshold are not frost.

- max_gap:

  Maximum interval in seconds between usable observations. Defaults to
  1200 seconds (20 minutes).

## Value

A tibble with grouping columns, `date`, and `frost_duration` in hours or
`frost_sum` in degrees Celsius days. Frost sum is the sum of
`(threshold - temperature) * interval / 24 hours` over frost intervals.

## Details

[`maximum_temperature()`](https://tidyweather.bangyou.me/reference/maximum_temperature.md)
checks for days with a maximum below `threshold`; these cause an error
because frost can extend outside the night window. Its BoM maximum
covers 9 am on the labelled date to 9 am the next day in local standard
time, not a midnight-to-midnight calendar day. A frost window is omitted
if its corresponding daily maximum is unavailable. Consequently these
functions currently support the Australian locations accepted by
[`maximum_temperature()`](https://tidyweather.bangyou.me/reference/maximum_temperature.md).

Each recorded temperature is held constant until the next usable
observation; temperatures are not interpolated. Intervals crossing a
window boundary are split at the boundary. Each window is complete only
when usable observations bracket both boundaries and every intervening
observation interval is at most `max_gap`. Incomplete windows are
omitted with a warning. The daytime gap between consecutive windows is
excluded. Missing temperatures are not usable observations and missing
timestamps are ignored.

## Examples

``` r
times <- as.POSIXct("2021-06-20", tz = "UTC") + 0:96 * 3600
weather <- data.frame(timestamp = times,
                      temperature = 2 + 5 * cos(2 * pi * (0:96 - 15) / 24))
frost_duration(weather, timestamp, temperature, -27.5, 153, max_gap = 3600)
#> Warning: incomplete 9 am windows omitted (window start dates): 2021-06-24
#> Warning: incomplete frost windows or unavailable daily maxima omitted: 2021-06-20, 2021-06-24
#> # A tibble: 3 × 2
#>   date       frost_duration
#>   <date>              <dbl>
#> 1 2021-06-21           3.63
#> 2 2021-06-22           3.63
#> 3 2021-06-23           3.63
frost_sum(weather, timestamp, temperature, -27.5, 153, max_gap = 3600)
#> Warning: incomplete 9 am windows omitted (window start dates): 2021-06-24
#> Warning: incomplete frost windows or unavailable daily maxima omitted: 2021-06-20, 2021-06-24
#> # A tibble: 3 × 2
#>   date       frost_sum
#>   <date>         <dbl>
#> 1 2021-06-21     0.256
#> 2 2021-06-22     0.256
#> 3 2021-06-23     0.256
```
