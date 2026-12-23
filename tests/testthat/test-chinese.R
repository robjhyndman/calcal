test_that("chinese", {
  expect_equal(
    dragon_festival(2025:2026),
    gregorian_date(2025:2026, c(5, 6), c(31, 19))
  )
  expect_equal(
    chinese_new_year(2025:2026),
    gregorian_date(2025:2026, c(1, 2), c(29, 17))
  )
  expect_equal(
    qing_ming(2025:2026),
    gregorian_date(2025:2026, c(4, 4), c(4, 5))
  )
  expect_equal(
    gregorian_date(2025, 6, 1:10) |>
      as_chinese() |>
      cal_chinese$from_rd() |>
      cal_chinese$to_rd(),
    gregorian_date(2025, 6, 1:10) |> vctrs::vec_data()
  )
})

test_that("japanese", {
  expect_equal(
    gregorian_date(2025, 6, 1:10) |>
      as_japanese() |>
      cal_japanese$from_rd() |>
      cal_japanese$to_rd(),
    gregorian_date(2025, 6, 1:10) |> vctrs::vec_data()
  )
})

test_that("korean", {
  expect_equal(
    gregorian_date(2025, 6, 1:10) |>
      as_korean() |>
      cal_korean$from_rd() |>
      cal_korean$to_rd(),
    gregorian_date(2025, 6, 1:10) |> vctrs::vec_data()
  )
})

test_that("vietnamese", {
  expect_equal(
    gregorian_date(2025, 6, 1:10) |>
      as_vietnamese() |>
      cal_vietnamese$from_rd() |>
      cal_vietnamese$to_rd(),
    gregorian_date(2025, 6, 1:10) |> vctrs::vec_data()
  )
})

test_that("chinese dates before and after 1929", {
  dates <- gregorian_date(c(1920, 2020), 1, 1)
  expect_equal(
    as_chinese(dates),
    c(as_chinese(dates[1]), as_chinese(dates[2]))
  )
  # Hong Kong Observatory conversion tables
  expect_equal(
    as_chinese(dates),
    chinese_date(c(76, 78), c(56, 36), c(11, 12), FALSE, c(11, 7))
  )
  expect_equal(
    chinese_new_year(1927:1931),
    do.call(c, lapply(1927:1931, chinese_new_year))
  )
})

test_that("dates near leap months that differ from the Chinese calendar", {
  rd <- as_gregorian(c("2012-05-29", "2012-06-11", "2017-07-27", "2017-08-09"))
  for (cal in list(cal_japanese, cal_korean)) {
    expect_equal(cal$to_rd(cal$from_rd(vec_data(rd))), vec_data(rd))
  }
  rd <- vec_data(gregorian_date(1997, 1, 1:31))
  expect_equal(cal_vietnamese$to_rd(cal_vietnamese$from_rd(rd)), rd)
})

test_that("korean dates before 1908 match Calendrica 4.0", {
  rd <- c(
    600041,
    605816,
    615452,
    624509,
    634394,
    641619,
    648282,
    656371,
    663819,
    670869,
    678468,
    687615
  )
  parts <- list(
    year = c(
      3976,
      3992,
      4018,
      4043,
      4070,
      4090,
      4108,
      4130,
      4151,
      4170,
      4191,
      4216
    ),
    month = c(9, 7, 12, 9, 10, 7, 10, 12, 5, 9, 6, 7),
    leap_month = as.logical(c(0, 0, 0, 0, 0, 0, 1, 0, 0, 0, 0, 0)),
    day = c(28, 15, 24, 16, 8, 27, 16, 14, 20, 12, 22, 15)
  )
  expect_equal(cal_korean$from_rd(rd), parts)
  expect_equal(cal_korean$to_rd(parts), rd)
  # Time zone was not used
  expect_equal(zone(korean_location(696607:696608)), c(3809 / 450, 8.5))
})

test_that("korean years before 0", {
  rd <- c(-946000, -900000, -854973)
  expect_equal(cal_korean$from_rd(rd)$year, c(-257, -131, -7))
  expect_equal(cal_korean$to_rd(cal_korean$from_rd(rd)), rd)
})

test_that("chinese, japanese, korean and vietnamese validation", {
  # Month 6 was repeated in 2025, and month 12 of 2024 had 29 days
  for (cal in list(cal_chinese, cal_japanese, cal_korean, cal_vietnamese)) {
    rd <- 739200:739900
    parts <- cal$from_rd(rd)
    expect_equal(vec_data(as_date(parts, cal)), rd)
    short <- which(parts$day == 29 & c(diff(parts$day) < 0, FALSE))[1]
    bad <- lapply(parts, `[`, short)
    bad$day <- 30
    expect_error(as_date(bad, cal), "does not exist")
  }
  expect_no_error(chinese_date(78, 42, 6, TRUE, 1))
  expect_error(chinese_date(78, 42, 5, TRUE, 1), "does not exist")
  expect_error(korean_date(4358, 5, TRUE, 1), "does not exist")
  expect_error(chinese_date(78, 61, 5, FALSE, 1), "between 1 and 60")
})

test_that("chinese_new_year_on_or_before for vectors", {
  # Before and after new year on 29 January 2025
  rd <- vec_data(gregorian_date(2025, c(1, 7), 1))
  expect_equal(
    chinese_new_year_on_or_before(rd, chinese_location),
    vec_data(gregorian_date(2024:2025, c(2, 1), c(10, 29)))
  )
})

test_that("chinese names", {
  expect_equal(
    chinese_sexagesimal_name(c(1, 8, 60)),
    c("Jia-Zi", "Xin-Wei", "Gui-Hai")
  )
  expect_equal(
    chinese_name_difference("Jia-Zi", chinese_sexagesimal_name(2:61)),
    1:60
  )
  # Values from the Lisp code
  rd <- c(-5000, 1, 738000, 739250)
  expect_equal(
    chinese_day_name(rd),
    chinese_name(c(5, 6, 5, 5), c(7, 4, 3, 5))
  )
  expect_equal(
    chinese_day_name_on_or_before("Jia-Zi", rd),
    c(-5054, -14, 737986, 739246)
  )
})

test_that("chinese marriage augury and age", {
  # Values from the Lisp code
  expect_equal(
    chinese_year_marriage_augury(78, c(30:42, 60)),
    c(WIDOW, 3, 1, 0, 3, 1, 0, 3, 0, BRIGHT, 3, 0, 3, 0)
  )
  expect_equal(chinese_age(730000, c(720000, 730000, 739250)), c(NA, 1, 26))
})
