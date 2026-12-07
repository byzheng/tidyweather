# Validate sub-daily weather records

Check timestamps and temperatures together or independently. Timestamp
checks detect duplicates and unexpected sampling intervals. Temperature
checks detect missing values and optionally extremes, rapid changes, and
daily minima away from nautical dawn. Records are not changed or filled.
Temperature-only checks require timestamps but do not report timestamp
duplicates or unexpected intervals; use the timestamp check for those.

## Usage

``` r
check_sub_daily(
  data,
  timestamp = "timestamp",
  temperature = "temperature",
  sampling_interval = c(600, 1200),
  temperature_range = NULL,
  slope_limit = NULL,
  curvature_limit = NULL,
  latitude = NULL,
  longitude = NULL,
  sunrise_tolerance = 10800
)

assert_sub_daily(
  data,
  timestamp = "timestamp",
  temperature = "temperature",
  sampling_interval = c(600, 1200),
  temperature_range = NULL,
  slope_limit = NULL,
  curvature_limit = NULL,
  latitude = NULL,
  longitude = NULL,
  sunrise_tolerance = 10800
)

check_sub_daily_times(
  data,
  timestamp = "timestamp",
  sampling_interval = c(600, 1200)
)

assert_sub_daily_times(
  data,
  timestamp = "timestamp",
  sampling_interval = c(600, 1200)
)

check_sub_daily_temperature(
  data,
  timestamp = "timestamp",
  temperature = "temperature",
  sampling_interval = c(600, 1200),
  temperature_range = NULL,
  slope_limit = NULL,
  curvature_limit = NULL,
  latitude = NULL,
  longitude = NULL,
  sunrise_tolerance = 10800
)

assert_sub_daily_temperature(
  data,
  timestamp = "timestamp",
  temperature = "temperature",
  sampling_interval = c(600, 1200),
  temperature_range = NULL,
  slope_limit = NULL,
  curvature_limit = NULL,
  latitude = NULL,
  longitude = NULL,
  sunrise_tolerance = 10800
)
```

## Arguments

- data:

  A non-empty data frame containing timestamps and, except for
  timestamp-only checks, temperatures.

- timestamp, temperature:

  \<[`tidy-select`](https://dplyr.tidyverse.org/reference/dplyr_tidy_select.html)\>
  Columns containing `POSIXct` timestamps and numeric temperatures,
  respectively. Each selection must identify exactly one column.
  Defaults to columns named `timestamp` and `temperature`.

- sampling_interval:

  Inclusive minimum and maximum intervals in seconds, defaulting to
  `c(600, 1200)` (10 to 20 minutes). Both bounds must be positive and
  less than one day. A single number specifies an exact interval.

- temperature_range:

  Optional ordered, finite, inclusive numeric bounds for temperature. If
  `NULL`, no range check is performed.

- slope_limit, curvature_limit:

  Optional non-negative limits. Slope is the change in temperature per
  second; curvature is the difference between consecutive slopes. Only
  consecutive, non-missing observations within the accepted interval are
  used. Observations at duplicate timestamps are excluded from these
  checks. If a limit is `NULL`, that check is skipped.

- latitude, longitude:

  Optional site coordinates, as numeric values or expressions evaluated
  in `data`, such as column names. Each must contain exactly one unique
  finite value per group. Use `.env` to refer explicitly to a value
  outside `data` when a column has the same name. If both are supplied,
  daily temperature minima are compared with nautical dawn. This check
  is meaningful only for suitably complete temperature records.

- sunrise_tolerance:

  Maximum difference in seconds between a daily minimum and nautical
  dawn; defaults to 10800 (3 hours).

## Value

The `check_` functions return `TRUE` when valid, otherwise a single
diagnostic string. The `assert_` functions return `data` invisibly when
valid and stop with an error otherwise. Invalid configuration or column
selections raise errors in both forms.

## Details

Timestamps are sorted for checking, and intervals are measured in
elapsed seconds. The timestamp check counts all rows at duplicated
timestamps. A single observation has no intervals to check. Grouped data
frames are checked separately within each non-empty group. Diagnostics
identify the groups with issues; the same timestamp may appear in
different groups.

For the optional dawn check, the closest occurrence of a tied daily
minimum is used. Errors from
[`sun_rise_set()`](https://tidyweather.bangyou.me/reference/sun_rise_set.md),
such as polar day or night, are propagated.

## Examples

``` r
times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:3 * 900
weather <- data.frame(timestamp = times, temperature = c(12, 13, 14, 15))
check_sub_daily(weather, temperature_range = c(-50, 60))
#> [1] TRUE
check_sub_daily_times(weather["timestamp"])
#> [1] TRUE
check_sub_daily_temperature(weather, temperature_range = c(-50, 60))
#> [1] TRUE
weather |> assert_sub_daily() |> nrow()
#> [1] 4

# Select differently named columns and validate them in a pipeline.
observations <- data.frame(observed_at = times, air_temp = c(12, 13, 14, 15))
observations |>
  assert_sub_daily_times(timestamp = observed_at) |>
  assert_sub_daily_temperature(timestamp = observed_at, temperature = air_temp,
                               temperature_range = c(-50, 60))

# Use a different pair of coordinates for each site.
sites <- data.frame(
  site = rep(c("a", "b"), each = 3),
  timestamp = c(sun_rise_set(as.Date("2021-06-21"), -27.5, 153, angle = 12) + 0:2 * 900,
                sun_rise_set(as.Date("2021-06-21"), 0, 100, angle = 12) + 0:2 * 900),
  temperature = rep(c(10, 11, 12), 2),
  site_latitude = rep(c(-27.5, 0), each = 3),
  site_longitude = rep(c(153, 100), each = 3)
)
sites |>
  dplyr::group_by(site) |>
  assert_sub_daily(latitude = site_latitude, longitude = site_longitude)
#> Warning: Not enough valid dates to check sunrise
#> Warning: Not enough valid dates to check sunrise

# Invalid data return a diagnostic string from the check function.
observations$air_temp[2] <- NA
check_sub_daily_temperature(observations, timestamp = observed_at,
                            temperature = air_temp)
#> [1] "1 missing temperature values"
```
