# Daily minimum temperature from sub-daily records

Safely calculate daily minimum temperatures. Grouping by calendar date
can select a late-night value (e.g. 23:59) that is lower than the
temperature around sunrise. Three methods are available:

## Usage

``` r
minimum_temperature(
  data,
  timestamp,
  temperature,
  offset = NULL,
  latitude = NULL,
  longitude = NULL,
  max_lag = 3,
  max_gap = 1200,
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

- offset:

  Optional single number of hours (method 2) by which timestamps are
  shifted back before grouping by date.

- latitude, longitude:

  Optional site coordinates in degrees (method 3), given as a column
  name or a number. They must resolve to a single value (per group for
  grouped data). Both must be supplied together. Not combinable with
  `offset`.

- max_lag:

  Maximum acceptable absolute lag in hours between the times of minima
  on consecutive dates; defaults to 3.

- max_gap:

  Maximum gap in seconds between usable observations or between a day
  boundary and its nearest observation. Defaults to 1200 seconds (20
  minutes). Use a value appropriate for the sampling interval.

- ...:

  Additional arguments passed to
  [`center_time()`](https://tidyweather.bangyou.me/reference/center_time.md)
  (e.g. `angle`).

## Value

A tibble with one row per date: `date` (the grouping date, in the
shifted frame), `temperature` (minimum), `timestamp` (original timestamp
of the minimum), `shifted_timestamp` (timestamp used for grouping),
`hour` (decimal clock hour of the shifted timestamp), `lag` (hours
relative to the previous date's minimum, `NA` unless dates are
consecutive) and `lag_ok` (`FALSE` if `abs(lag) > max_lag`). Ties use
the earliest timestamp. Missing temperatures are not usable
observations; missing timestamps are ignored.

## Details

1.  Default: group by calendar date in the time zone of `timestamp`.

2.  `offset`: shift timestamps back by a fixed number of hours (e.g. 6)
    before grouping by date.

3.  `latitude` and `longitude`: use
    [`center_time()`](https://tidyweather.bangyou.me/reference/center_time.md)
    to centre sunrise at 12:00 before grouping by date.

The timestamp of each minimum is stored. Consecutive daily minima should
occur at similar times, so the lag between the clock times of
consecutive minima (in the shifted frame, for consecutive dates only) is
calculated and a warning is issued when it exceeds `max_lag`.

A day is complete when usable observations cover it with no gap longer
than `max_gap`, including the gaps from midnight to the first
observation and from the last observation to the following midnight.
Completeness is checked in the shifted time frame, using local day
boundaries (including daylight-saving transitions). This checks sampling
coverage, not whether an unobserved temperature was lower. Incomplete
days are omitted with a warning. A minimum at the first or last
timestamp of the input series is also omitted with a warning, even if
its day passes the coverage check.

## Examples

``` r
times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:47 * 3600
weather <- data.frame(timestamp = times,
                      temperature = 15 + 5 * cos(2 * pi * (0:47 - 18) / 24))
minimum_temperature(weather, timestamp, temperature, max_gap = 3600)
#> # A tibble: 2 × 7
#>   date       temperature timestamp           shifted_timestamp    hour   lag
#>   <date>           <dbl> <dttm>              <dttm>              <dbl> <dbl>
#> 1 2021-06-21          10 2021-06-21 06:00:00 2021-06-21 06:00:00     6    NA
#> 2 2021-06-22          10 2021-06-22 06:00:00 2021-06-22 06:00:00     6     0
#> # ℹ 1 more variable: lag_ok <lgl>
minimum_temperature(weather, timestamp, temperature, offset = 6,
                    max_gap = 3600)
#> Warning: incomplete days omitted: 2021-06-20, 2021-06-22
#> # A tibble: 1 × 7
#>   date       temperature timestamp           shifted_timestamp    hour   lag
#>   <date>           <dbl> <dttm>              <dttm>              <dbl> <dbl>
#> 1 2021-06-21          10 2021-06-21 06:00:00 2021-06-21 00:00:00     0    NA
#> # ℹ 1 more variable: lag_ok <lgl>
minimum_temperature(weather, timestamp, temperature, latitude = -27.5,
                    longitude = 153, max_gap = 3600)
#> Warning: incomplete days omitted: 2021-06-21, 2021-06-23
#> # A tibble: 1 × 7
#>   date       temperature timestamp           shifted_timestamp    hour   lag
#>   <date>           <dbl> <dttm>              <dttm>              <dbl> <dbl>
#> 1 2021-06-22          10 2021-06-22 06:00:00 2021-06-22 11:47:55  11.8    NA
#> # ℹ 1 more variable: lag_ok <lgl>

# Coordinates from columns, calculated per site with group_by
two_sites <- rbind(
    cbind(weather, site = "A", lat = -27.5, lon = 153),
    cbind(weather, site = "B", lat = -28.5, lon = 152.5))
two_sites |>
    dplyr::group_by(site) |>
    minimum_temperature(timestamp, temperature,
                        latitude = lat, longitude = lon, max_gap = 3600)
#> Warning: incomplete days omitted: 2021-06-21, 2021-06-23
#> Warning: incomplete days omitted: 2021-06-21, 2021-06-23
#> # A tibble: 2 × 8
#> # Groups:   site [2]
#>   site  date       temperature timestamp           shifted_timestamp    hour
#>   <chr> <date>           <dbl> <dttm>              <dttm>              <dbl>
#> 1 A     2021-06-22          10 2021-06-22 06:00:00 2021-06-22 11:47:55  11.8
#> 2 B     2021-06-22          10 2021-06-22 06:00:00 2021-06-22 11:43:57  11.7
#> # ℹ 2 more variables: lag <dbl>, lag_ok <lgl>

sub_daily <- system.file("extdata", "hourly-example.csv", package = "tidyweather")
if (file.exists(sub_daily)) {
    library(ggplot2)
    weather <- read.csv(sub_daily)
    weather$timestamp <- as.POSIXct(weather$timestamp, tz = "Australia/Brisbane")
    mint <- minimum_temperature(weather, timestamp, temperature, max_gap = 3600)
    weather |>
       ggplot() +
       geom_line(aes(x = timestamp, y = temperature),color = "gray") +
       geom_point(aes(x = timestamp, y = temperature), 
           data = mint, size = 4) +
       labs(
           x = "Timestamp",
           y = "Temperature (°C)"
       ) +
       scale_shape_manual(values = c("New" = 25, "Old" = 24)) +
       theme_bw() +
       theme(legend.position = "inside",
           legend.position.inside = c(0.8, 0.8))
}
#> Warning: 2 daily minimum(s) differ by more than 3 hours in time from the previous day: 2025-05-26, 2025-05-27
#> Warning: No shared levels found between `names(values)` of the manual scale and the
#> data's shape values.
```
