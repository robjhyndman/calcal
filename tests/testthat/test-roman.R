test_that("roman", {
  expect_equal(roman_date(2025, 5, 1, 13, FALSE), as_roman("2025-05-02"))
  expect_error(roman_date(2025, 13, 1))
  expect_equal(as_roman("1990-02-21"), roman_date(1990, 2, 3, 6, FALSE))
})

test_that("roman dates don't use methods for utils::roman", {
  x <- roman_date(2025, 5, 1, 13, FALSE)
  expect_s3_class(x, "roman_date")
  expect_false(inherits(x, "roman"))
  expect_output(print(x), "2025-Apr|2025-May")
  expect_equal(x + 1, as_roman("2025-05-03"))
  expect_equal(x - 1, as_roman("2025-05-01"))
  expect_equal(seq(x, by = 1, length.out = 3), as_roman("2025-05-02") + 0:2)
})

test_that("roman validation", {
  # All dates in ordinary and leap years are valid
  rd <- vec_data(julian_date(2023, 1, 1)) + 0:1100
  expect_equal(vec_data(as_date(cal_roman$from_rd(rd), cal_roman)), rd)
  # 6 Kalends March occurs twice in a leap year
  expect_equal(
    as_julian(roman_date(2024, 3, 1, 6, c(FALSE, TRUE))),
    julian_date(2024, 2, 24:25)
  )
  expect_error(roman_date(2023, 3, 1, 6, TRUE), "leap years")
  expect_error(roman_date(2024, 3, 1, 5, TRUE), "leap day")
  expect_error(roman_date(2024, 3, 1, 17, FALSE), "count")
  expect_error(roman_date(2024, 3, 2, 7, FALSE), "count")
  expect_error(roman_date(2024, 3, 3, 9, FALSE), "count")
})

test_that("olympiads", {
  # Values from the Lisp code
  expect_equal(olympiad_from_julian_year(-1), c(194, 4))
  for (year in c(-776, -1, 1, 2024)) {
    expect_equal(
      julian_year_from_olympiad(olympiad_from_julian_year(year)),
      year
    )
  }
})
