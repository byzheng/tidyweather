# Checking and interpolating sub-daily weather records

Weather station records can contain small timestamp deviations, missing
measurements, and longer outages. This vignette checks a synthetic
temperature series and fills short gaps without changing the original
observations. The examples use separate groups for each site.

``` r

library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
library(tidyweather)

start <- as.POSIXct("2021-06-21 00:00:00", tz = "Australia/Brisbane")
offsets <- c(0, 901, 2700, 3600, 19800, 20700)
weather <- data.frame(
  site = rep(c("north", "south"), each = length(offsets)),
  timestamp = rep(start + offsets, 2),
  temperature = c(1.4, 0.8, -0.5, NA, 1.0, 1.5,
                  2.0, 1.4, 0.2, -0.2, 1.5, 2.0),
  quality = "observed"
)

observations <- weather |> group_by(site)
observations
#> # A tibble: 12 × 4
#> # Groups:   site [2]
#>    site  timestamp           temperature quality 
#>    <chr> <dttm>                    <dbl> <chr>   
#>  1 north 2021-06-21 00:00:00         1.4 observed
#>  2 north 2021-06-21 00:15:01         0.8 observed
#>  3 north 2021-06-21 00:45:00        -0.5 observed
#>  4 north 2021-06-21 01:00:00        NA   observed
#>  5 north 2021-06-21 05:30:00         1   observed
#>  6 north 2021-06-21 05:45:00         1.5 observed
#>  7 south 2021-06-21 00:00:00         2   observed
#>  8 south 2021-06-21 00:15:01         1.4 observed
#>  9 south 2021-06-21 00:45:00         0.2 observed
#> 10 south 2021-06-21 01:00:00        -0.2 observed
#> 11 south 2021-06-21 05:30:00         1.5 observed
#> 12 south 2021-06-21 05:45:00         2   observed
```

The expected interval is 15 minutes. The second timestamp is one second
late, the 00:30 record is absent, one temperature is missing, and both
sites have an outage lasting more than three hours.

## Check record quality

Use
[`check_sub_daily()`](https://tidyweather.bangyou.me/reference/check_sub_daily.md)
to check timestamps and temperatures together. Here, the inclusive
interval bounds of 899 and 901 seconds allow one second of timestamp
jitter. The temperature range is an example, not a universal quality
limit; choose limits appropriate for the site and instruments.

``` r

observations |>
  check_sub_daily(
    sampling_interval = c(899, 901),
    temperature_range = c(-20, 50)
  )
#> [1] "site = north: 2 unexpected sampling intervals; 1 missing temperature values; site = south: 2 unexpected sampling intervals"
```

The result is `TRUE` when the selected checks pass, or a diagnostic
string identifying issues and their groups. Checks do not modify the
records. Timestamp and temperature checks can also be run separately:

``` r

observations |>
  check_sub_daily_times(sampling_interval = c(899, 901))
#> [1] "site = north: 2 unexpected sampling intervals; site = south: 2 unexpected sampling intervals"

observations |>
  check_sub_daily_temperature(temperature_range = c(-20, 50))
#> [1] "site = north: 1 missing temperature values"
```

The timestamp check reports duplicates and intervals outside the
requested bounds, including gaps; it does not distinguish an outage from
other unexpected intervals. The temperature check can also use
site-specific range, slope, and curvature limits.
[`assert_sub_daily()`](https://tidyweather.bangyou.me/reference/check_sub_daily.md)
and the corresponding independent assertions stop with an error when
their checks fail, which is useful when a pipeline requires clean
inputs.

## Review missing and duplicate records

Interpolation requires finite, non-missing timestamps and temperatures
and no duplicate timestamps within a site. Inspect problems before
choosing a remedy; conflicting duplicates should be reconciled against
the source rather than discarded automatically.

``` r

observations |>
  filter(is.na(timestamp) | is.na(temperature))
#> # A tibble: 1 × 4
#> # Groups:   site [1]
#>   site  timestamp           temperature quality 
#>   <chr> <dttm>                    <dbl> <chr>   
#> 1 north 2021-06-21 01:00:00          NA observed

observations |>
  filter(duplicated(timestamp) | duplicated(timestamp, fromLast = TRUE))
#> # A tibble: 0 × 4
#> # Groups:   site [0]
#> # ℹ 4 variables: site <chr>, timestamp <dttm>, temperature <dbl>, quality <chr>
```

For this example, suppose the missing temperature cannot be recovered.
The following creates a separate interpolation input without that
incomplete row; `weather` remains unchanged. In a real workflow, retain
the original records and document any corrections or exclusions.

``` r

complete_observations <- observations |>
  filter(!is.na(timestamp), !is.na(temperature))
```

Omitting a temperature makes the time between its neighboring
observations larger. The interpolation limit below applies to that
**actual elapsed time**, not to a count of rows.

## Fill eligible gaps without shifting observations

The default `regular = FALSE` retains each original timestamp and
temperature. For eligible gaps, timestamps are inserted at the recording
interval from the preceding observation. `max_gap = 3` permits
interpolation only when the two bounding observations are at most three
hours apart.

``` r

filled <- complete_observations |>
  interpolate_temperature(timestamp, temperature,
                          interval = "15 min", max_gap = 3)

filled |>
  filter(timestamp <= start + 3600) |>
  select(site, timestamp, temperature, quality, interpolated)
#> # A tibble: 9 × 5
#> # Groups:   site [2]
#>   site  timestamp           temperature quality  interpolated
#>   <chr> <dttm>                    <dbl> <chr>    <lgl>       
#> 1 north 2021-06-21 00:00:00       1.4   observed FALSE       
#> 2 north 2021-06-21 00:15:01       0.8   observed FALSE       
#> 3 north 2021-06-21 00:30:01       0.150 NA       TRUE        
#> 4 north 2021-06-21 00:45:00      -0.5   observed FALSE       
#> 5 south 2021-06-21 00:00:00       2     observed FALSE       
#> 6 south 2021-06-21 00:15:01       1.4   observed FALSE       
#> 7 south 2021-06-21 00:30:01       0.800 NA       TRUE        
#> 8 south 2021-06-21 00:45:00       0.2   observed FALSE       
#> 9 south 2021-06-21 01:00:00      -0.2   observed FALSE
```

`interpolated` is `TRUE` for estimated temperatures. Other columns, such
as `quality`, are `NA` at inserted timestamps; grouping columns remain
available. By default, temperatures are interpolated linearly using
elapsed time. The original 00:15:01 timestamp is not rounded, so the
inserted time after it is 00:30:01. No timestamps are inserted in the
longer outage in this mode.

If `interval` is omitted, the function estimates the dominant interval
separately for each group. Supply the known interval when the usual
cadence is poorly represented or when automatic detection is uncertain.

Check the result again rather than assuming all quality issues have been
resolved. The temperature check now passes, but the timestamp check
still reports the long outages:

``` r

filled |>
  check_sub_daily_temperature(temperature_range = c(-20, 50))
#> [1] TRUE

filled |>
  check_sub_daily_times(sampling_interval = c(899, 901))
#> [1] "site = north: 1 unexpected sampling intervals; site = south: 1 unexpected sampling intervals"
```

## Use a regular grid when needed

For analyses that require a fixed grid, set `regular = TRUE`. Each
site’s grid starts at its earliest input timestamp and advances in
elapsed seconds. A shifted observation is **not** treated as an exact
grid observation, and its original row is not retained in the grid
output. Keep the original data when using this mode.

``` r

grid <- complete_observations |>
  interpolate_temperature(
    timestamp, temperature, interval = "15 min", max_gap = 3, regular = TRUE
  )

grid |>
  filter(site == "south", timestamp <= start + 1800) |>
  select(site, timestamp, temperature, quality, interpolated)
#> # A tibble: 3 × 5
#> # Groups:   site [1]
#>   site  timestamp           temperature quality  interpolated
#>   <chr> <dttm>                    <dbl> <chr>    <lgl>       
#> 1 south 2021-06-21 00:00:00       2     observed FALSE       
#> 2 south 2021-06-21 00:15:00       1.40  NA       TRUE        
#> 3 south 2021-06-21 00:30:00       0.800 NA       TRUE
```

The 00:15 grid value is estimated because the original timestamp was
00:15:01. An exact match retains its observed temperature and other
columns.

Grid points inside gaps exceeding `max_gap` have `NA` temperatures
rather than estimates. Such rows have `interpolated = FALSE`: `FALSE`
alone does not mean that a non-missing observation exists.

``` r

grid |>
  filter(site == "south",
         timestamp %in% (start + c(3600, 7200, 10800, 19800))) |>
  select(site, timestamp, temperature, interpolated)
#> # A tibble: 4 × 4
#> # Groups:   site [1]
#>   site  timestamp           temperature interpolated
#>   <chr> <dttm>                    <dbl> <lgl>       
#> 1 south 2021-06-21 01:00:00        -0.2 FALSE       
#> 2 south 2021-06-21 02:00:00        NA   FALSE       
#> 3 south 2021-06-21 03:00:00        NA   FALSE       
#> 4 south 2021-06-21 05:30:00         1.5 FALSE
```

Both modes use elapsed time across daylight saving transitions and
preserve the timestamp time zone. They do not extrapolate beyond the
first or last observation.

## Considerations for frost-duration analysis

Interpolated values are estimates, especially around the freezing
threshold. Keep the `interpolated` flag, inspect gaps and the original
observations, and choose `max_gap` to suit the intended analysis. Do not
treat an unfilled outage as either frost or non-frost. For calculations
on individual vectors,
[`interpolate_temperature_vec()`](https://tidyweather.bangyou.me/reference/interpolate_temperature.md)
provides the same interpolation options.
