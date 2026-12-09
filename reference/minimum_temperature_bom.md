# Daily minimum temperature from sub-daily records (BoM convention)

Calculate daily minimum temperatures with the Bureau of Meteorology
(BoM) convention also used by SILO: the minimum of the 24 hours from 9
am on the previous day to 9 am on the day, in local standard time
without daylight saving. The minimum is assigned to the day of the 9 am
reading.

## Usage

``` r
minimum_temperature_bom(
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

A tibble with one row per complete window: `date` (the day of the 9 am
reading at the end of the window), `temperature` (minimum) and
`timestamp` (original timestamp of the minimum). Ties use the earliest
timestamp. Missing temperatures are not usable observations; missing
timestamps are ignored.

## Details

The local standard time is derived from the coordinates with
[`oz_standard_utc_offset()`](https://tidyweather.bangyou.me/reference/oz_standard_utc_offset.md),
so the site must be in Australia. The calculation uses the instant of
each timestamp, so it does not depend on the time zone attribute of
`timestamp`; it assumes the instants are correct.

## Observation windows

For a window from 9 am on day D to 9 am on day D + 1, the minimum is
labelled D + 1 and the maximum is labelled D. Thus, the minimum and
maximum labelled with the same date come from different windows.

The extreme is determined from all usable observations in the window,
regardless of when it occurs. For example, a temperature before 9 am on
D + 1 may be the maximum labelled D, even if it is warmer than the
preceding afternoon. No correction is applied.

This implementation includes the 9 am observation at the start of the
window and excludes the one at its end. BoM's exact treatment of an
observation at 9 am has not been verified. Values are calculated from
the supplied observations and can differ from BoM's measured extrema
when sampling intervals miss a peak or trough. BoM notes that historical
observation practices, including the use of daylight saving, have
varied.

A window is complete when usable observations cover it with no gap
longer than `max_gap`, including the gaps between the window boundaries
and the nearest observations. This checks sampling coverage, not whether
an unobserved temperature was lower. Incomplete windows are omitted with
a warning.

## References

Bureau of Meteorology,
<https://www.bom.gov.au/climate/cdo/about/about-airtemp-data.shtml>
(About Air Temperature Data).

## See also

[`maximum_temperature_bom()`](https://tidyweather.bangyou.me/reference/maximum_temperature_bom.md),
[`minimum_temperature()`](https://tidyweather.bangyou.me/reference/minimum_temperature.md)

## Examples

``` r
times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:71 * 3600
weather <- data.frame(timestamp = times,
                      temperature = 15 + 5 * cos(2 * pi * (0:71 - 18) / 24))
minimum_temperature_bom(weather, timestamp, temperature,
                        latitude = -27.5, longitude = 153, max_gap = 3600)
#> Warning: incomplete 9 am windows omitted (window start dates): 2021-06-20, 2021-06-23
#> # A tibble: 2 × 3
#>   date       temperature timestamp          
#>   <date>           <dbl> <dttm>             
#> 1 2021-06-22          10 2021-06-22 06:00:00
#> 2 2021-06-23          10 2021-06-23 06:00:00
```
