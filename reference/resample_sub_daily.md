# Adaptively resample irregular sub-daily records

Reduces unnecessarily high-frequency observations while keeping
observations that already have an acceptable interval. Unlike
conventional resampling, no fixed clock windows, interpolation or
regularisation are used: observations are aggregated sequentially, based
on the observed intervals. No quality control or outlier detection is
performed; use
[`check_sub_daily()`](https://tidyweather.bangyou.me/reference/check_sub_daily.md)
separately.

## Usage

``` r
resample_sub_daily(
  data,
  timestamp,
  temperature,
  min_interval = 10,
  target_interval = NULL,
  method = mean,
  ...,
  n = FALSE,
  duration = FALSE
)
```

## Arguments

- data:

  A data frame, optionally grouped (e.g. by station or sensor).

- timestamp:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Column with the date-times (`POSIXct`).

- temperature:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Column with the numeric values to aggregate.

- min_interval:

  Minimum acceptable interval between consecutive observations, in
  minutes. Default is 10.

- target_interval:

  Optional maximum duration of an aggregation group, in minutes. `NULL`
  (default) means no limit.

- method:

  Function used to aggregate the values of a group. It receives a
  numeric vector without missing values and must return a single number.
  Default is [`mean()`](https://rdrr.io/r/base/mean.html).

- ...:

  Additional arguments passed to `method`.

- n:

  If `TRUE`, add column `n` with the number of observations in each
  group.

- duration:

  If `TRUE`, add column `duration` with the duration of each group in
  minutes (last minus first timestamp).

## Value

A tibble with the grouping columns, `timestamp`, `temperature` (keeping
their original names) and optionally `n` and `duration`. Other columns
are dropped.

## Algorithm

Observations are sorted chronologically (within each group) and
processed sequentially, starting with the first observation as the
current group. For each following observation:

1.  If the interval from the previous observation is `>= min_interval`,
    the current group is closed and a new group starts with this
    observation.

2.  Otherwise the observation is added to the current group, unless
    `target_interval` is given and adding it would make the group
    duration (last minus first timestamp) exceed `target_interval`. In
    that case the current group is closed and a new group starts.

3.  If `target_interval` is given and the group duration equals
    `target_interval` after adding the observation, the group is closed.

The final group is closed at the end of the series. A closed group is
aggregated with `method` and is labelled with the timestamp of its last
observation. Groups with a single observation keep their original
timestamp and value.

With `target_interval = NULL` there is no limit on the duration of a
group, so continuous high-frequency data collapse into a single record.

## Special cases

- Duplicated timestamps have a zero interval (always `< min_interval`)
  and are therefore aggregated with their neighbours.

- Missing values are removed before applying `method`. If all values in
  a group are missing, the result is `NA` (not `NaN`).

- Missing or infinite timestamps are not allowed and give an error.

- Grouped data frames are processed independently for each group and the
  grouping columns are kept.

## Examples

``` r
t0 <- as.POSIXct("2021-06-21 10:00", tz = "Australia/Brisbane")
d <- data.frame(
    timestamp = t0 + 60 * c(0, 15, 16, 17, 30, 45),
    temperature = c(20, 20.5, 20.6, 20.4, 21, 21.5)
)
# 10:15-10:17 are aggregated into one record at 10:17
resample_sub_daily(d, timestamp, temperature, n = TRUE)
#> # A tibble: 4 × 3
#>   timestamp           temperature     n
#>   <dttm>                    <dbl> <int>
#> 1 2021-06-21 10:00:00        20       1
#> 2 2021-06-21 10:17:00        20.5     3
#> 3 2021-06-21 10:30:00        21       1
#> 4 2021-06-21 10:45:00        21.5     1

# Limit the duration of groups for continuous high-frequency data
d <- data.frame(
    timestamp = t0 + 60 * 0:60,
    temperature = seq(20, 22, length.out = 61)
)
resample_sub_daily(d, timestamp, temperature, target_interval = 15, n = TRUE, duration = TRUE)
#> # A tibble: 4 × 4
#>   timestamp           temperature     n duration
#>   <dttm>                    <dbl> <int>    <dbl>
#> 1 2021-06-21 10:15:00        20.2    16       15
#> 2 2021-06-21 10:31:00        20.8    16       15
#> 3 2021-06-21 10:47:00        21.3    16       15
#> 4 2021-06-21 11:00:00        21.8    13       12
```
