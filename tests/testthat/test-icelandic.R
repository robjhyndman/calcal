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
