test_that("astronomical", {
  melbourne <- location(-37.8136, 144.9631, 31, 10)
  expect_equal(
    sunrise(gregorian_date(2025, 1, 1), melbourne),
    time_of_day(hour = 5, minute = 0, second = 25.00),
    tolerance = 1e-3
  )
  expect_equal(
    sunset(gregorian_date(2025, 1, 1), melbourne),
    time_of_day(hour = 19, minute = 46, second = 39.75),
    tolerance = 1e-3
  )
  # Urbana sunset (p422)
  expect_equal(
    sunset(gregorian_date(1945, 11, 12), location(40.1, -88.2, 225, -6)),
    time_of_day(16, 42, 10.74),
    tolerance = .001
  )
  # Nunavut during summer
  expect_equal(
    sunset(gregorian_date(1945, 11, 12), location(82.3, -62.19, 0, -5)),
    time_of_day(NA, NA, NA)
  )
})

test_that("lunar", {
  april2025 <- gregorian_date(2025, 4, 1:30)
  expect_true(all(diff(lunar_phase(april2025)) < 15))
  # New moon
  expect_true(abs(lunar_phase(as_gregorian("2025-04-28"))) < 3)
  expect_true(as_gregorian("2025-04-27") %in% new_moons(2025))
  # Full moon
  expect_true(abs(lunar_phase(as_gregorian("2025-04-13")) - 180) < 1)
  expect_true(as_gregorian("2025-04-13") %in% full_moons(2025))
  melbourne <- location(-37.8136, 144.9631, 31, 10)
  expect_equal(
    moonrise(gregorian_date(2025, 1, 1), melbourne),
    time_of_day(hour = 5, minute = 42, second = 36),
    tolerance = .1
  )
  expect_equal(
    moonset(gregorian_date(2025, 1, 1), melbourne),
    time_of_day(hour = 21, minute = 11, second = 26),
    tolerance = .1
  )
})

test_that("moonset away from Greenwich", {
  # Compare with Calendrica 4.0
  dates <- gregorian_date(2025, 1, 5:9)
  new_york <- location(40.7, -74, 10, -5)
  auckland <- location(-36.85, 174.76, 0, 12)
  expect_equal(
    as.numeric(moonset(dates, new_york)),
    c(23.3348, NA, 0.5510, 1.7875, 3.0674),
    tolerance = 1e-4
  )
  expect_equal(
    as.numeric(moonset(dates, auckland)),
    c(23.1645, 23.5873, NA, 0.0414, 0.5558),
    tolerance = 1e-4
  )
})

test_that("full_moons", {
  # Compare with Calendrica 4.0
  expect_equal(
    full_moons(2025),
    gregorian_date(2025, 1:12, c(13, 12, 14, 13, 12, 11, 10, 9, 7, 7, 5, 4))
  )
})

test_that("vectorized searches give the same results as single searches", {
  tee <- c(738000.3, NA, -5000, 739250.9)
  expect_equal(
    lunar_phase_at_or_after(FULL, tee),
    vapply(tee, \(x) lunar_phase_at_or_after(FULL, x), numeric(1))
  )
  loc <- location(c(40.7, 64.8), c(-74, -147.7), c(10, 100), c(-5, -9))
  dates <- gregorian_date(2025, 1, 6:7)
  expect_equal(
    moonset(dates, loc),
    c(moonset(dates[1], loc[1]), moonset(dates[2], loc[2]))
  )
  # Includes several dates in the same month and a missing value
  rd <- c(739000:739004, NA, 739100)
  for (cal in list(cal_ohebrew, cal_oislamic, cal_saudi, cal_babylonian)) {
    parts <- cal$from_rd(rd)
    single <- do.call(rbind, lapply(rd, \(x) as.data.frame(cal$from_rd(x))))
    expect_equal(as.data.frame(parts), single)
    expect_equal(cal$to_rd(parts), rd)
  }
})

test_that("ephemeris_correction has no jumps between 2050 and 2151", {
  tee <- vec_data(gregorian_date(2045:2155, 7, 1))
  expect_true(all(abs(diff(ephemeris_correction(tee))) * 86400 < 5))
})

test_that("sunrise with polar and other locations", {
  date <- gregorian_date(2025, 6, 21)
  loc <- location(c(-37.8, 69.6, 40.7), c(145, 18.9, -74), 10, c(10, 1, -5))
  expect_equal(
    as.numeric(sunrise(date, loc)),
    vapply(1:3, \(i) as.numeric(sunrise(date, loc[i])), numeric(1))
  )
  expect_equal(is.na(sunrise(date, loc)), c(FALSE, TRUE, FALSE))
})

test_that("sunset after midnight", {
  # Compare with Calendrica 4.0
  date <- 739423
  fairbanks <- location(64.84, -147.72, 136, -8)
  expect_equal(
    sunset_moment(date, fairbanks) - date,
    1.0460822,
    tolerance = 1e-6
  )
  expect_equal(as.numeric(sunset(date, fairbanks)), 1.105974, tolerance = 1e-5)
  new_york <- location(40.7, -74, 10, -5)
  expect_equal(moonlag(739345, new_york), -0.71443885, tolerance = 1e-6)
  expect_equal(
    bruin_best_view(739345, new_york) - 739345,
    0.65805674,
    tolerance = 1e-6
  )
})

test_that("solar altitude and arc of vision", {
  # Values from the Lisp code
  tee <- c(738000, 739250.25)
  expect_equal(
    solar_altitude(tee, UJJAIN),
    c(-6.401389048343162, 41.5125389399841)
  )
  expect_equal(
    arc_of_vision(tee, BABYLON),
    c(77.0037831084754, 0.5487005074937201)
  )
})

test_that("months forced to start early", {
  # Values from the Lisp code
  expect_equal(
    early_month_p(736100 + 10 * 0:5, location(60, 0, 0, 0)),
    c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)
  )
  expect_false(any(early_month_p(738900 + 29 * 0:5, HEBREW_LOCATION)))
})

test_that("phasis_on_or_after with several locations", {
  # Values from the Lisp code
  expect_equal(
    phasis_on_or_after(
      c(738900, 739050, 739080),
      c(ISLAMIC_LOCATION, location(60, 0, 0, 0), location(60, 0, 0, 0))
    ),
    c(738927, 739077, 739198)
  )
})

test_that("sidereal solar longitude", {
  # Values from the Lisp code, modified as suggested in the errata (item 16)
  expect_equal(
    sidereal_solar_longitude(c(738000, 739000)),
    c(101.95246306075347, 10.110812043567478),
    tolerance = 1e-9
  )
})

test_that("new moons before and after widely spaced moments", {
  tee <- c(-1e6, NA, 0, 739000.5, 1e6)
  n <- new_moon_before(tee)
  expect_equal(nth_new_moon(n) <= tee, c(TRUE, NA, TRUE, TRUE, TRUE))
  expect_equal(nth_new_moon(n + 1) > tee, c(TRUE, NA, TRUE, TRUE, TRUE))
  expect_equal(new_moon_at_or_after(tee), n + 1)
})

test_that("moonlag at high latitudes", {
  # No sunset or moonset
  expect_true(is.na(moonlag(340770, location(82.93285, -120.6631, 53, -8))))
})
