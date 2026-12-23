test_that("icelandic", {
  expect_equal(
    icelandic_date(2025, 1, 6, 0:6) |>
      cal_icelandic$from_rd() |>
      cal_icelandic$to_rd(),
    icelandic_date(2025, 1, 6, 0:6) |> vctrs::vec_data()
  )
})

test_that("icelandic dates in both seasons", {
  rd <- 738521:739616
  expect_equal(cal_icelandic$to_rd(cal_icelandic$from_rd(rd)), rd)
  # First days of summer and winter
  expect_equal(
    as_gregorian(icelandic_date(2024, 1:2, 1, c(4, 6))),
    gregorian_date(2024, c(4, 10), c(25, 26))
  )
  expect_equal(
    is.na(icelandic_date(c(2024, NA, 2024), c(1, 1, 2), 1, 6)),
    c(FALSE, TRUE, FALSE)
  )
})

test_that("icelandic validation", {
  rd <- 736000:740100
  parts <- cal_icelandic$from_rd(rd)
  expect_equal(vec_data(as_date(parts, cal_icelandic)), rd)
  # Summer has week 28 only in leap years
  long <- unique(parts$year[parts$season == 1 & parts$week == 28])
  expect_no_error(icelandic_date(long, 1, 28, 4))
  expect_error(icelandic_date(long[1] + 1, 1, 28, 4), "does not exist")
  expect_error(icelandic_date(long[1] + 1, 1, 28, 0), "does not exist")
})

test_that("icelandic weekdays", {
  expect_equal(
    day_of_week(icelandic_date(2025, 1, 6, c(1, 5))),
    c("M\u00e1nudagur", "F\u00f6studagur")
  )
})

test_that("missing icelandic dates", {
  expect_equal(
    format(icelandic_date(c(2024, NA), 1, 1, 4)),
    c("2024-Sum-01-Thu", "NA-NA-NA-NA")
  )
})
