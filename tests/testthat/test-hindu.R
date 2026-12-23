test_that("hindu_solar", {
  expect_equal(
    hindu_solar_date(1947, 3, 1:10) |>
      cal_hindu_solar$from_rd() |>
      cal_hindu_solar$to_rd(),
    hindu_solar_date(1947, 3, 1:10) |> vctrs::vec_data()
  )
  expect_equal(
    as_hindu_solar(0),
    hindu_solar_date(-78, 10, 20)
  )
})

test_that("hindu_lunar", {
  expect_equal(
    hindu_lunar_date(1947, 3, FALSE, 19:29, FALSE) |>
      cal_hindu_lunar$from_rd() |>
      cal_hindu_lunar$to_rd(),
    hindu_lunar_date(1947, 3, FALSE, 19:29, FALSE) |> vctrs::vec_data()
  )
  expect_equal(
    as_hindu_lunar(0),
    hindu_lunar_date(57, 11, FALSE, 19, FALSE)
  )
  expect_equal(
    vec_data(gregorian_date(2025, 7, 15)),
    vec_data(hindu_lunar_date(2082, 4, FALSE, 20, FALSE))
  )
})

test_that("hindu_lunar round trip", {
  # Includes leap months, leap days and expunged days
  rd <- 738521:739616
  h <- cal_hindu_lunar$from_rd(rd)
  expect_true(any(h$leap_day) & any(h$leap_month))
  expect_equal(cal_hindu_lunar$to_rd(h), rd)
})

test_that("diwali based on the moon at sunset", {
  expect_equal(
    diwali(2020:2028, method = "sunset"),
    gregorian_date(
      2020:2028,
      c(11, 11, 10, 11, 11, 10, 11, 10, 10),
      c(14, 4, 24, 12, 1, 20, 8, 29, 17)
    )
  )
  # Compare with the Lisp code in item 71 of the published errata
  years <- c(1800, 1844, 1900, 1960, 2085, 2137, 2188, 2200)
  expect_equal(
    vec_data(diwali(years, method = "sunset")),
    c(657361, 673455, 693891, 715802, 761457, 780474, 799078, 803479)
  )
  expect_equal(diwali(2025), diwali(2025, method = "kartika"))
  expect_error(diwali(2025, method = "sunrise"), "should be one of")
})

test_that("hindu_holidays", {
  # Compare with Calendrica 4.0
  expect_equal(
    diwali(c(1910, 1972, 2034, 2097)),
    gregorian_date(c(1910, 1972, 2034, 2097), 11, c(2, 6, 11, 4))
  )
  expect_true(
    # Get within 2 days for Diwali
    all(
      abs(
        diwali(2024:2026) -
          gregorian_date(2024:2026, c(11, 10, 11), c(1, 21, 8))
      ) <=
        2
    )
  )
  expect_equal(
    shiva(2024:2027),
    gregorian_date(2024:2027, c(3, 2, 2, 3), c(8, 26, 15, 6))
  )
  expect_equal(
    rama(2023:2027),
    gregorian_date(2023:2027, c(3, 4, 4, 3, 4), c(30, 17, 6, 26, 15))
  )
  expect_equal(
    mesha_sankranti(c(2000, 2025:2026)),
    gregorian_date(c(2000, 2025:2026), 4, c(13, 14, 14))
  )
  expect_equal(
    sacred_wednesdays(2025:2026),
    as_gregorian(c("2025-2-5", "2025-10-29", "2026-7-22"))
  )
  expect_equal(
    hindu_lunar_new_year(2024:2026),
    gregorian_date(2024:2026, c(4, 3, 3), c(9, 30, 19))
  )
})

test_that("temporal hours", {
  date <- vec_data(gregorian_date(2025, c(3, 6, 12), c(20, 21, 21)))
  # Reykjavik has sunset after midnight in June
  for (loc in list(UJJAIN, location(64.15, -21.94, 0, 0))) {
    day <- daytime_temporal_hour(date, loc)
    night <- nighttime_temporal_hour(date, loc)
    expect_true(all(day > 0 & night > 0))
    expect_equal(day[1], 1 / 24, tolerance = 0.05)
    expect_equal(night[1], 1 / 24, tolerance = 0.05)
    expect_equal(12 * (day + night), rep(1, 3), tolerance = 0.01)
  }
  # No sunrise or sunset
  polar <- location(82.3, -62.19, 0, -5)
  expect_true(is.na(daytime_temporal_hour(date[3], polar)))
  expect_true(is.na(nighttime_temporal_hour(date[3], polar)))
})

test_that("standard_from_sundial", {
  date <- vec_data(gregorian_date(2025, 1, 1))
  rise <- date + as.numeric(sunrise(date + 0:1, UJJAIN)) / 24 + 0:1
  set <- date + as.numeric(sunset(date + -1:0, UJJAIN)) / 24 + -1:0
  expect_equal(
    standard_from_sundial(date + c(0, 6, 12, 18, 24) / 24, UJJAIN) - date,
    c(
      mean(c(set[1], rise[1])),
      rise[1],
      mean(c(rise[1], set[2])),
      set[2],
      mean(c(set[2], rise[2]))
    ) -
      date,
    tolerance = 1e-6
  )
})

test_that("old_hindu_solar", {
  expect_equal(
    old_hindu_solar_date(5126, 3, 1:10) |>
      cal_old_hindu_solar$from_rd() |>
      cal_old_hindu_solar$to_rd(),
    old_hindu_solar_date(5126, 3, 1:10) |> vctrs::vec_data()
  )
})

test_that("old_hindu_lunar", {
  expect_equal(
    old_hindu_lunar_date(5126, 3, FALSE, 1:10) |>
      cal_old_hindu_lunar$from_rd() |>
      cal_old_hindu_lunar$to_rd(),
    old_hindu_lunar_date(5126, 3, FALSE, 1:10) |> vctrs::vec_data()
  )
})

test_that("hindu_lunar_date is exported", {
  expect_true("hindu_lunar_date" %in% getNamespaceExports("calcal"))
})

test_that("hindu validation", {
  rd <- 739000:740100
  # Lunar days can be skipped
  for (cal in list(cal_hindu_lunar, cal_old_hindu_lunar)) {
    parts <- cal$from_rd(rd)
    expect_equal(vec_data(as_date(parts, cal)), rd)
    bad <- lapply(parts, `[`, which(diff(parts$day) == 2)[1])
    bad$day <- bad$day + 1
    expect_error(as_date(bad, cal), "does not exist")
  }
  # Solar months have different lengths
  for (cal in list(cal_hindu_solar, cal_old_hindu_solar)) {
    parts <- cal$from_rd(rd)
    expect_equal(vec_data(as_date(parts, cal)), rd)
    bad <- lapply(parts, `[`, which(diff(parts$day) == -29)[1])
    bad$day <- 31
    expect_error(as_date(bad, cal), "does not exist")
  }
  # Month 10 was skipped in year 57
  expect_error(hindu_lunar_date(57, 10, FALSE, 19, FALSE), "does not exist")
  # There was no leap month 1 in 2082
  expect_error(hindu_lunar_date(2082, 1, TRUE, 5, FALSE), "does not exist")
})

test_that("full-moon scheme", {
  rd <- 739000:740100
  expect_equal(fixed_from_hindu_fullmoon(hindu_fullmoon_from_fixed(rd)), rd)
})

test_that("karana", {
  expect_equal(karana(c(1, 2, 8, 9, 57:60)), c(0, 1, 7, 1, 7:10))
})

test_that("Hindu events close to sunrise", {
  # Values from the Lisp code
  expect_equal(
    as_hindu_lunar(c(
      "1965-06-09",
      "1967-10-02",
      "1976-06-15",
      "1982-10-03",
      "2033-07-17",
      "2040-12-29"
    )),
    hindu_lunar_date(
      c(2022, 2024, 2033, 2039, 2090, 2097),
      c(3, 6, 3, 7, 4, 9),
      c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE),
      c(10, 28, 19, 15, 21, 26),
      FALSE
    )
  )
  expect_equal(
    granularity(as_hindu_solar(gregorian_date(2165, 11, 17:19)), "day"),
    c(29, 1, 2)
  )
  expect_equal(rama(1848), gregorian_date(1848, 4, 11))
})

test_that("old Hindu solar months starting at sunrise", {
  # Values from the Lisp code
  expect_equal(
    as_old_hindu_solar(c(
      "2227-04-19",
      "2227-04-20",
      "2227-05-20",
      "2227-05-21"
    )),
    old_hindu_solar_date(
      c(5327, 5328, 5328, 5328),
      c(12, 1, 1, 2),
      c(30, 1, 31, 1)
    )
  )
  expect_no_error(old_hindu_solar_date(144, 1, 1:31))
  rd <- HINDU_EPOCH + 365 * 144 + 0:100
  expect_equal(
    fixed_from_old_hindu_solar(old_hindu_solar_from_fixed(rd)),
    rd
  )
})

test_that("sundial functions are vectorised", {
  tee <- 739000 + c(0.1, 0.3, 0.6, 0.9)
  expect_equal(
    hindu_standard_from_sundial(tee),
    sapply(tee, hindu_standard_from_sundial)
  )
  loc <- c(UJJAIN, MECCA, PARIS, TEHRAN)
  each <- function(tee) {
    mapply(\(x, i) standard_from_sundial(x, loc[i]), tee, seq_along(loc))
  }
  expect_equal(standard_from_sundial(tee, loc), each(tee))
  expect_equal(standard_from_sundial(739000.1, loc), each(739000.1))
})

test_that("astronomical Hindu calendars", {
  # Tamil New Year, and the start of the lunar year (Ugadi)
  expect_equal(
    as_astro_hindu_solar(gregorian_date(2022:2025, 4, 14)),
    astro_hindu_solar_date(1944:1947, 1, 1)
  )
  ugadi <- as.list(as_astro_hindu_lunar(
    c("2022-04-02", "2023-03-22", "2024-04-09", "2025-03-30")
  ))
  expect_equal(ugadi$year, 2079:2082)
  expect_equal(ugadi$month, rep(1, 4))
  expect_equal(ugadi$day, rep(1, 4))
  # Leap months in 2023 and 2026
  leap <- as.list(as_astro_hindu_lunar(c("2023-08-01", "2026-06-01")))
  expect_equal(leap$month, c(5, 3))
  expect_equal(leap$leap_month, c(TRUE, TRUE))
  expect_error(
    astro_hindu_lunar_date(2081, 5, TRUE, 10, FALSE),
    "does not exist"
  )
  expect_error(astro_hindu_solar_date(1946, 13, 1), "month must be")
  expect_error(astro_hindu_solar_date(1946, 9, 32), "does not exist")
  expect_equal(is.na(as_astro_hindu_lunar(c(NA, 739000))), c(TRUE, FALSE))
})
