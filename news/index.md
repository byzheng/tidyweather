# Changelog

## tidyweather 0.1.0

CRAN release: 2026-01-17

- This is the first release of tidyweather.

## tidyweather 0.2.0

CRAN release: 2026-02-19

- Add new functions related with thermal time
- Use optree to manage package options

## tidyweather 0.3.0

CRAN release: 2026-08-20

- Add new function (interpolate_hourly_sin_pp_adjusted) related with
  thermal time

## tidyweather 0.3.1

- Rename argument name in function day_length and thermal_time from lat
  to latitude

## tidyweather 0.3.2

CRAN release: 2026-09-24

- Add a new example weather data

## tidyweather 0.3.3

CRAN release: 2026-10-16

- Add a new function wang_engel_tt related with thermal time

## tidyweather 0.3.4

CRAN release: 2026-11-05

- Add a new function sun_rise_set to calculate sunrise and sunset times
  (or the time of the sun reaching a given angle below the horizon) for
  a vector of dates at a site.

## tidyweather 0.3.5

- Add a new function dew_point to calculate dew point temperature from
  air temperature and relative humidity.
- Add a new function relative_humidity to calculate relative humidity
  from air temperature and dew point temperature.

## tidyweather 0.3.6

- Require that latitude and longitude vectors contain exactly one unique
  value.
- Add check_sub_daily function to perform quality checks on sub-daily
  weather data
- Add grouped data-frame and vector interfaces, interpolate_temperature
  and interpolate_temperature_vec, to fill eligible gaps while
  preserving station observations.
- Add a vignette on checking and interpolating sub-daily weather
  records.
