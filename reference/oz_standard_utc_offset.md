# Australian standard time offset from coordinates

Return the offset from UTC (in hours) of the local standard time, which
has no daylight saving, at the given coordinates in Australia. The
Bureau of Meteorology (BoM) defines its observation days in this time.

## Usage

``` r
oz_standard_utc_offset(latitude, longitude)
```

## Arguments

- latitude, longitude:

  Coordinates in degrees (numeric vectors of the same length, or one of
  them of length one).

## Value

A numeric vector of UTC offsets in hours (8, 9.5 or 10).

## Details

The standard time zones follow state borders:

- Western Australia (west of 129 degrees E): UTC+8.

- Northern Territory and South Australia: UTC+9.5.

- Queensland, New South Wales, Victoria, Tasmania and the ACT: UTC+10.

Queensland north of 26 degrees S between 138 and 141 degrees E uses
UTC+10, and the Broken Hill area of New South Wales (approximately 141
to 142 degrees E and 31 to 32.5 degrees S) uses UTC+9.5.

Coordinates must lie within 112 to 154 degrees E and 44 to 9 degrees S,
which covers mainland Australia, Tasmania and nearby islands (for
example King Island and the Torres Strait Islands). Locations outside
this range, such as Lord Howe, Norfolk, Christmas, Cocos (Keeling) and
Macquarie Islands, are not supported and give an error.

## Examples

``` r
oz_standard_utc_offset(latitude = -27.5, longitude = 153)    # Brisbane
#> [1] 10
oz_standard_utc_offset(latitude = -34.9, longitude = 138.6)  # Adelaide
#> [1] 9.5
oz_standard_utc_offset(latitude = -31.95, longitude = 115.9) # Perth
#> [1] 8
# Australian cities example

offset <- data.frame(
    City = c("Brisbane", "Sydney", "Melbourne", "Hobart", "Canberra", "Adelaide", 
              "Darwin", "Alice Springs", "Coober Pedy", "Perth", "Kalgoorlie", "Broome"),
    Latitude = c(-27.47, -33.87, -37.81, -42.88, -35.28, -34.93, -12.46, -23.70, 
               -29.01, -31.95, -30.75, -17.96),
    Longitude = c(153.03, 151.21, 144.96, 147.33, 149.13, 138.60, 130.84, 133.88, 
               134.75, 115.86, 121.47, 122.24)
) |>
    dplyr::mutate(StandardUTCOffset = oz_standard_utc_offset(Latitude, Longitude)) 

oz_df <- oz::ozRegion()
oz_df$rangey
#> [1] -44 -10
oz_lines <- list()
for (i in seq(oz_df$lines)) {
    oz_lines[[i]] <- data.frame(x = oz_df$lines[[i]]$x, y = oz_df$lines[[i]]$y, 
        g = i)
}
oz_lines <- do.call(rbind, oz_lines)
offset |>
    ggplot2::ggplot() +
    ggplot2::geom_path(data = oz_lines, 
        ggplot2::aes(x = x, y = y, group = g), color = "gray") +
    ggplot2::geom_text(ggplot2::aes(x = Longitude, y = Latitude, 
        label = paste(City, StandardUTCOffset, sep = " "))) +
    ggplot2::theme_bw() +
    ggplot2::theme(
        axis.title = ggplot2::element_blank(), 
        axis.ticks = ggplot2::element_blank(), 
        axis.text = ggplot2::element_blank(), 
        panel.grid = ggplot2::element_blank(), 
        panel.border = ggplot2::element_blank()
    )
```
