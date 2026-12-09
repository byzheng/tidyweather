# Validate sub-daily weather records

Check timestamps and temperatures together or independently. Timestamp
checks detect duplicates and unexpected sampling intervals. Temperature
checks detect missing values, extremes, rapid changes, and optionally
daily minima away from sunrise. Records are not changed or filled.
Temperature-only checks require timestamps but do not report timestamp
duplicates or unexpected intervals; use the timestamp check for those.

## Usage

``` r
check_sub_daily(
  data,
  timestamp = "timestamp",
  temperature = "temperature",
  sampling_interval = c(600, 1200),
  temperature_range = weather_options$get("quality.temperature.range"),
  slope_limit = weather_options$get("quality.temperature.slope_limit"),
  curvature_limit = weather_options$get("quality.temperature.curvature_limit"),
  latitude = NULL,
  longitude = NULL,
  sunrise_tolerance = 10800,
  sunrise_bad_fraction = 0.5
)

assert_sub_daily(
  data,
  timestamp = "timestamp",
  temperature = "temperature",
  sampling_interval = c(600, 1200),
  temperature_range = weather_options$get("quality.temperature.range"),
  slope_limit = weather_options$get("quality.temperature.slope_limit"),
  curvature_limit = weather_options$get("quality.temperature.curvature_limit"),
  latitude = NULL,
  longitude = NULL,
  sunrise_tolerance = 10800,
  sunrise_bad_fraction = 0.5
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
  temperature_range = weather_options$get("quality.temperature.range"),
  slope_limit = weather_options$get("quality.temperature.slope_limit"),
  curvature_limit = weather_options$get("quality.temperature.curvature_limit"),
  latitude = NULL,
  longitude = NULL,
  sunrise_tolerance = 10800,
  sunrise_bad_fraction = 0.5
)

assert_sub_daily_temperature(
  data,
  timestamp = "timestamp",
  temperature = "temperature",
  sampling_interval = c(600, 1200),
  temperature_range = weather_options$get("quality.temperature.range"),
  slope_limit = weather_options$get("quality.temperature.slope_limit"),
  curvature_limit = weather_options$get("quality.temperature.curvature_limit"),
  latitude = NULL,
  longitude = NULL,
  sunrise_tolerance = 10800,
  sunrise_bad_fraction = 0.5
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

  Ordered, finite, inclusive numeric bounds for temperature. Defaults to
  `weather_options$get("quality.temperature.range")`. If `NULL`, no
  range check is performed.

- slope_limit, curvature_limit:

  Optional non-negative limits in degrees Celsius per hour. Slope is the
  temperature change per hour; curvature is the difference between
  consecutive slopes, not a second derivative. Its value depends on the
  sampling interval. Only consecutive, non-missing observations within
  the accepted interval are used. Observations at duplicate timestamps
  are excluded from these checks. The defaults are
  `weather_options$get("quality.temperature.slope_limit")` and
  `weather_options$get("quality.temperature.curvature_limit")`,
  respectively. If a limit is `NULL`, that check is skipped.

- latitude, longitude:

  Optional site coordinates, as numeric values or expressions evaluated
  in `data`, such as column names. Each must contain exactly one unique
  finite value per group. Use `.env` to refer explicitly to a value
  outside `data` when a column has the same name. If both are supplied,
  daily temperature minima are compared with conventional sunrise (sun
  0.833 degrees below the horizon). This check is meaningful only for
  suitably complete temperature records and cannot establish the correct
  time zone on its own.

- sunrise_tolerance:

  Maximum difference in seconds between a daily minimum and sunrise;
  defaults to 10800 (3 hours).

- sunrise_bad_fraction:

  Maximum fraction of complete days whose minima may be farther from
  sunrise than `sunrise_tolerance`. If the fraction exceeds this value,
  a possible time-zone mismatch is reported. Defaults to 0.5. The upper
  `sampling_interval` bound is used as the maximum permitted gap when
  checking coverage in the shifted time frame; allow for small shifts in
  intervals when choosing that bound.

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

The optional sunrise check uses
[`minimum_temperature()`](https://tidyweather.bangyou.me/reference/minimum_temperature.md)
to group observations around conventional sunrise and select the
earliest tied minimum. It compares each complete day's minimum with that
day's calculated sunrise to detect a possible time-zone mismatch. At
least three complete days are needed; otherwise a warning is issued and
the sunrise check is skipped. Incomplete days are omitted with warnings
from
[`minimum_temperature()`](https://tidyweather.bangyou.me/reference/minimum_temperature.md).
Errors from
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
times <- as.POSIXct("2021-06-21", tz = "Australia/Brisbane") + 0:(5 * 96 - 1) * 900
dates <- as.Date(format(times, "%Y-%m-%d", tz = "Australia/Brisbane"))
dawn_a <- sun_rise_set(dates, -27.5, 153, timezone = "Australia/Brisbane", angle = 0.833)
dawn_b <- sun_rise_set(dates, 0, 100, timezone = "Australia/Brisbane", angle = 0.833)
sites <- data.frame(
  site = rep(c("a", "b"), each = length(times)),
  timestamp = rep(times, 2),
  temperature = c(15 + abs(as.numeric(times) - as.numeric(dawn_a)) / 3600,
                  15 + abs(as.numeric(times) - as.numeric(dawn_b)) / 3600),
  site_latitude = rep(c(-27.5, 0), each = length(times)),
  site_longitude = rep(c(153, 100), each = length(times))
)
sites |>
  dplyr::group_by(site) |>
  assert_sub_daily(latitude = site_latitude, longitude = site_longitude,
                   slope_limit = NULL, curvature_limit = NULL)
#> Warning: incomplete days omitted: 2021-06-20, 2021-06-25
#> Warning: incomplete days omitted: 2021-06-20, 2021-06-25

# Invalid data return a diagnostic string from the check function.
observations$air_temp[2] <- NA
check_sub_daily_temperature(observations, timestamp = observed_at,
                            temperature = air_temp)
#> [1] "1 missing temperature values"
```
