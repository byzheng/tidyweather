# Interpolate gaps in station temperature observations

Fill gaps only between observations no more than `max_gap` hours apart.
Elapsed seconds are used for intervals, including across daylight saving
time transitions. Missing or non-finite timestamps or temperatures, and
duplicate timestamps, are errors.

## Usage

``` r
interpolate_temperature(
  data,
  timestamp = "timestamp",
  temperature = "temperature",
  interval = NULL,
  max_gap = 3,
  method = "linear",
  regular = FALSE
)

interpolate_temperature_vec(
  x,
  y,
  interval = NULL,
  max_gap = 3,
  method = "linear",
  regular = FALSE
)
```

## Arguments

- data:

  A data frame, optionally grouped with
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html).

- timestamp, temperature:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns containing timestamps and temperatures. Each must select
  exactly one different, non-grouping column. Defaults to `timestamp`
  and `temperature`.

- interval:

  A positive interval such as `"15 min"` or `"1 hour"`, or `NULL` to
  estimate it. Seconds, minutes, hours, and days are supported.

- max_gap:

  Maximum elapsed time in hours between bounding temperatures for
  interpolation. Defaults to 3.

- method:

  `"linear"` or `"spline"`. The spline uses a monotone cubic
  interpolation within each connected segment, falling back to linear
  for two observations.

- regular:

  If `TRUE`, return a regular grid; otherwise retain the original
  timestamps and insert eligible missing timestamps.

- x:

  A vector of finite, non-missing `POSIXct` timestamps.

- y:

  Numeric, finite, non-missing temperatures.

## Value

`interpolate_temperature()` returns a data frame containing the input
columns and logical `interpolated`, sorted by time within each group.
`interpolate_temperature_vec()` returns a data frame with `x` in the
input time zone, `y`, and `interpolated`. Grid values in gaps exceeding
`max_gap` are `NA`. Missing values and exact original observations have
`interpolated = FALSE`. No extrapolation is performed.

## Details

With `regular = FALSE`, all original timestamps and temperatures are
retained. Within eligible gaps, missing timestamps are generated at
multiples of the interval from the preceding observation. A candidate
within 5% of an interval of an existing timestamp is not inserted.

With `regular = TRUE`, the grid starts at the earliest input timestamp
and advances by the interval in elapsed seconds, ending at or before the
latest input timestamp. Only an exact timestamp match is considered an
original observation; other grid values are estimates, even for small
shifts.

Automatic interval detection selects the most populated cluster of
consecutive timestamp differences within 1% (at least two seconds),
using the shortest cluster in a tie. Its median is snapped to a standard
5, 10, 15, 30, or 60 minute interval when within 1%. Detection can be
unreliable when the usual interval is not represented; supply `interval`
in that case. Fewer than two timestamps require no interval.

`interpolate_temperature()` accepts a data frame and processes each
group independently. It preserves grouping and other columns at exact
original timestamps; other columns are `NA` for new timestamps. In
regular mode, shifted original rows are not retained. The input must not
already have an `interpolated` column, and the selected columns cannot
be grouping columns. `interpolate_temperature_vec()` provides the same
calculation for vectors.

## Examples

``` r
times <- as.POSIXct("2021-06-21 00:00:00", tz = "Australia/Brisbane") +
  c(0, 900, 2700, 3600)
temperatures <- c(3, 2, 0, 1)
interpolate_temperature_vec(times, temperatures)
#>                     x y interpolated
#> 1 2021-06-21 00:00:00 3        FALSE
#> 2 2021-06-21 00:15:00 2        FALSE
#> 3 2021-06-21 00:30:00 1         TRUE
#> 4 2021-06-21 00:45:00 0        FALSE
#> 5 2021-06-21 01:00:00 1        FALSE
interpolate_temperature_vec(times, temperatures, interval = "15 min",
                            regular = TRUE)
#>                     x y interpolated
#> 1 2021-06-21 00:00:00 3        FALSE
#> 2 2021-06-21 00:15:00 2        FALSE
#> 3 2021-06-21 00:30:00 1         TRUE
#> 4 2021-06-21 00:45:00 0        FALSE
#> 5 2021-06-21 01:00:00 1        FALSE

weather <- data.frame(site = rep(c("A", "B"), each = 4),
                      timestamp = rep(times, 2),
                      temperature = rep(temperatures, 2))
weather |>
  dplyr::group_by(site) |>
  interpolate_temperature(interval = "15 min")
#> # A tibble: 10 × 4
#> # Groups:   site [2]
#>    site  timestamp           temperature interpolated
#>    <chr> <dttm>                    <dbl> <lgl>       
#>  1 A     2021-06-21 00:00:00           3 FALSE       
#>  2 A     2021-06-21 00:15:00           2 FALSE       
#>  3 A     2021-06-21 00:30:00           1 TRUE        
#>  4 A     2021-06-21 00:45:00           0 FALSE       
#>  5 A     2021-06-21 01:00:00           1 FALSE       
#>  6 B     2021-06-21 00:00:00           3 FALSE       
#>  7 B     2021-06-21 00:15:00           2 FALSE       
#>  8 B     2021-06-21 00:30:00           1 TRUE        
#>  9 B     2021-06-21 00:45:00           0 FALSE       
#> 10 B     2021-06-21 01:00:00           1 FALSE       
```
