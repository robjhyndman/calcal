test_that("hebrew", {
  expect_equal(hebrew_date(5785, 4, 19), as_hebrew("2025-07-15"))
  expect_equal(
    as.Date(as_gregorian(hebrew_date(5785, 4, 19))),
    as.Date("2025-07-15")
  )
  expect_equal(
    hebrew_date(5785, 4, 19) |> vec_data(),
    gregorian_date(2025, 7, 15) |> vec_data()
  )
  expect_error(hebrew_date(5785, 13, 1))
  expect_error(hebrew_date(2025, 2, 30))
  expect_error(hebrew_date(2024.4, 2, 12))
  expect_no_error(hebrew_date(2025, 2, 28))
  expect_error(hebrew_date(1:3, 2:4, 5:6))
  expect_no_error(hebrew_date(1:3, 2:4, 5))

  # Holidays
  expect_equal(
    rosh_hashanah(2025:2030),
    as_gregorian(c(
      "2025-09-23",
      "2026-09-12",
      "2027-10-02",
      "2028-09-21",
      "2029-09-10",
      "2030-09-28"
    ))
  )
  expect_equal(
    passover(2025:2030),
    as_gregorian(c(
      "2025-04-13",
      "2026-04-02",
      "2027-04-22",
      "2028-04-11",
      "2029-03-31",
      "2030-04-18"
    ))
  )
  expect_equal(shavuot(2025:2030) - passover(2025:2030), rep(50, 6))
  expect_equal(
    yom_kippur(2025:2030),
    as_gregorian(c(
      "2025-10-02",
      "2026-09-21",
      "2027-10-11",
      "2028-09-30",
      "2029-09-19",
      "2030-10-07"
    ))
  )
  expect_equal(sukkot(2025:2030) - rosh_hashanah(2025:2030), rep(14, 6))
  expect_equal(
    hanukkah(2025:2030),
    as_gregorian(c(
      "2025-12-15",
      "2026-12-05",
      "2027-12-25",
      "2028-12-13",
      "2029-12-02",
      "2030-12-21"
    ))
  )
  expect_equal(
    purim(2025:2030),
    as_gregorian(c(
      "2025-03-14",
      "2026-03-03",
      "2027-03-23",
      "2028-03-12",
      "2029-03-01",
      "2030-03-19"
    ))
  )
})


test_that("ohebrew", {
  expect_equal(
    ohebrew_date(2774, 3, 1:4) |>
      cal_ohebrew$from_rd() |>
      cal_ohebrew$to_rd(),
    ohebrew_date(2774, 3, 1:4) |> vctrs::vec_data()
  )
})

test_that("samaritan", {
  expect_equal(
    samaritan_date(3663, 3, 1:10) |>
      cal_samaritan$from_rd() |>
      cal_samaritan$to_rd(),
    samaritan_date(3663, 3, 1:10) |> vctrs::vec_data()
  )
})

test_that("samaritan matches Calendrica 4.0", {
  rd <- c(
    738000,
    738025,
    738050,
    738075,
    738100,
    738125,
    738150,
    738175,
    738200,
    738225,
    738250,
    738275,
    738300,
    738325,
    738350,
    738375,
    738400,
    738425,
    738450,
    738475,
    738500,
    738525,
    738550,
    738575,
    738600,
    738625,
    738650,
    738675,
    738700,
    738725,
    738750,
    738775,
    739023
  )
  parts <- list(
    year = c(
      3659,
      3659,
      3660,
      3660,
      3660,
      3660,
      3660,
      3660,
      3660,
      3660,
      3660,
      3660,
      3660,
      3660,
      3660,
      3660,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3661,
      3662
    ),
    month = c(
      4,
      5,
      6,
      7,
      8,
      8,
      9,
      10,
      11,
      12,
      1,
      1,
      2,
      3,
      4,
      5,
      6,
      7,
      7,
      8,
      9,
      10,
      11,
      12,
      12,
      13,
      1,
      2,
      3,
      4,
      5,
      5,
      2
    ),
    day = c(
      20,
      15,
      11,
      6,
      2,
      27,
      23,
      18,
      14,
      9,
      5,
      30,
      25,
      20,
      16,
      11,
      7,
      2,
      27,
      22,
      18,
      13,
      9,
      5,
      30,
      25,
      21,
      16,
      12,
      7,
      3,
      28,
      10
    )
  )
  expect_equal(cal_samaritan$from_rd(rd), parts)
  expect_equal(cal_samaritan$to_rd(parts), rd)
})

test_that("observational Nisan matches Calendrica 4.0", {
  expect_equal(
    observational_hebrew_first_of_nisan(c(1821, 1878, 1916, 2025, 2068)),
    c(664835, 685655, 699533, 739341, 755051)
  )
})

test_that("observational dates are validated using their own months", {
  # Valid dates that do not exist on the Hebrew calendar
  expect_error(hebrew_date(5781, 6, 30))
  expect_no_error(ohebrew_date(5781, 6, 30))
  for (cal in list(cal_ohebrew, cal_samaritan, cal_babylonian)) {
    rd <- 738500:739600
    parts <- cal$from_rd(rd)
    expect_equal(vec_data(as_date(parts, cal)), rd)
    short <- which(parts$day == 29 & c(diff(parts$day) < 0, FALSE))[1]
    bad <- lapply(parts, `[`, short)
    bad$day <- 30
    expect_error(as_date(bad, cal), "does not exist")
  }
  expect_error(ohebrew_date(5785, 14, 1), "between 1 and 13")
})

test_that("molad", {
  # Values from the Lisp code
  expect_equal(
    molad(c(1, 3761, 5784, 5785), c(7, 13, 1, 7)),
    c(
      -1373427.0337962962,
      70.43005401234568,
      738984.9565200617,
      739162.1400848766
    )
  )
})

test_that("hebrew_birthday", {
  # Values from the Lisp code. The second birthdate is in the last month
  birthday <- function(rd) {
    vec_data(hebrew_birthday(as_gregorian(rd), c(5790, 5795)))
  }
  expect_equal(birthday(738000), c(741308, 743140))
  expect_equal(birthday(738200), c(741124, 742956))
})

test_that("hebrew validation messages list the invalid dates", {
  expect_error(hebrew_date(5784:5786, 13, 1), "the year 5785, 5786$")
  expect_error(hebrew_date(5784:5785, 2:3, 30), "in month 5784 - 2$")
})

test_that("omer", {
  # Values from the Lisp code
  date <- as_gregorian(c(738995, 739000, 739010, 739045, 739050))
  expect_equal(
    omer(date),
    list(weeks = c(NA, 0, 1, 6, NA), days = c(NA, 1, 4, 4, NA))
  )
})

test_that("yahrzeit", {
  # Values from the Lisp code for 5784 (a leap year) and 5785
  deaths <- hebrew_date(
    c(5700, 5700, 5700, 5700, 5701, 5710),
    c(8, 9, 12, 13, 12, 1),
    c(30, 30, 30, 14, 29, 15)
  )
  y5784 <- c(738837, 738867, 738955, 738969, 738954, 738999)
  y5785 <- c(739221, 739251, 739310, 739324, 739339, 739354)
  expect_equal(vec_data(yahrzeit(deaths, 5784)), y5784)
  expect_equal(vec_data(yahrzeit(deaths, 5785)), y5785)
  # Several years for one date
  for (i in seq_along(deaths)) {
    expect_equal(
      vec_data(yahrzeit(deaths[i], 5784:5785)),
      c(y5784[i], y5785[i])
    )
  }
  # Dates on other calendars
  expect_equal(yahrzeit(as_gregorian(deaths), 5785), yahrzeit(deaths, 5785))
  expect_equal(
    yahrzeit_in_gregorian(deaths[4], 2024),
    as_gregorian(738969)
  )
})

test_that("yom ha-zikkaron, sh'ela and birkath ha-hama", {
  expect_equal(
    yom_ha_zikkaron(2022:2026),
    gregorian_date(2022:2026, c(5, 4, 5, 4, 4), c(4, 25, 13, 30, 21))
  )
  expect_equal(sh_ela(2022:2024), gregorian_date(2022:2024, 12, c(5, 6, 5)))
  # Every 28 years
  expect_equal(
    birkath_ha_hama(1950:2040),
    gregorian_date(c(1953, 1981, 2009, 2037), 4, 8)
  )
  expect_equal(birkath_ha_hama(2025), gregorian_date())
})
