test_that("french", {
  expect_equal(
    french_date(233, 8, 1:10) |>
      cal_french$from_rd() |>
      cal_french$to_rd(),
    french_date(233, 8, 1:10) |> vctrs::vec_data()
  )
})

test_that("afrench", {
  expect_equal(
    afrench_date(1474, 3, 1:10) |>
      cal_afrench$from_rd() |>
      cal_afrench$to_rd(),
    afrench_date(1474, 3, 1:10) |> vctrs::vec_data()
  )
})

test_that("french validation", {
  # Years 3, 7 and 11 were leap years
  for (year in 1:14) {
    if (year %in% c(3, 7, 11)) {
      expect_equal(french_date(year, 13, 6) + 1, french_date(year + 1, 1, 1))
    } else {
      expect_error(french_date(year, 13, 6), "5 days")
    }
  }
  expect_error(french_date(3, 13, 7), "5 or 6 days")
})
