test_that("standard time follows Australian time zones", {
    # Brisbane, Sydney, Melbourne, Hobart, Canberra
    expect_equal(oz_standard_utc_offset(-27.47, 153.03), 10)
    expect_equal(oz_standard_utc_offset(-33.87, 151.21), 10)
    expect_equal(oz_standard_utc_offset(-37.81, 144.96), 10)
    expect_equal(oz_standard_utc_offset(-42.88, 147.33), 10)
    expect_equal(oz_standard_utc_offset(-35.28, 149.13), 10)
    # Adelaide, Darwin, Alice Springs, Coober Pedy
    expect_equal(oz_standard_utc_offset(-34.93, 138.60), 9.5)
    expect_equal(oz_standard_utc_offset(-12.46, 130.84), 9.5)
    expect_equal(oz_standard_utc_offset(-23.70, 133.88), 9.5)
    expect_equal(oz_standard_utc_offset(-29.01, 134.75), 9.5)
    # Perth, Kalgoorlie, Broome
    expect_equal(oz_standard_utc_offset(-31.95, 115.86), 8)
    expect_equal(oz_standard_utc_offset(-30.75, 121.47), 8)
    expect_equal(oz_standard_utc_offset(-17.96, 122.24), 8)
})

test_that("borders and exceptions are handled", {
    # North-west Queensland is west of 141 E but uses +10
    expect_equal(oz_standard_utc_offset(-20.73, 139.49), 10) # Mount Isa
    expect_equal(oz_standard_utc_offset(-25.90, 139.35), 10) # Birdsville
    # Just south of 26 S on the same meridian is South Australia
    expect_equal(oz_standard_utc_offset(-27.00, 139.5), 9.5)
    # Broken Hill (NSW) uses South Australian time, Wilcannia does not
    expect_equal(oz_standard_utc_offset(-31.96, 141.47), 9.5)
    expect_equal(oz_standard_utc_offset(-31.56, 143.38), 10)
    # Vectorised
    expect_equal(oz_standard_utc_offset(c(-27.47, -31.95), c(153.03, 115.86)),
                c(10, 8))
})

test_that("coordinates are validated", {
    expect_error(oz_standard_utc_offset(51.5, -0.12), "only supported for Australia")
    expect_error(oz_standard_utc_offset(-100, 150), "Latitude")
    expect_error(oz_standard_utc_offset(-27, 200), "Longitude")
    expect_error(oz_standard_utc_offset(NA_real_, 150), "finite")
    expect_error(oz_standard_utc_offset("a", 150), "finite")
})

