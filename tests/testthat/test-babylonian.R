test_that("babylonian", {
  expect_equal(
    babylonian_date(2152, 4, FALSE, 1:3) |>
      cal_babylonian$from_rd() |>
      cal_babylonian$to_rd(),
    babylonian_date(2152, 4, FALSE, 1:3) |> vctrs::vec_data()
  )
})

test_that("babylonian leap months", {
  # The leap month is usually month 12, but is month 6 in 2336
  expect_no_error(babylonian_date(c(2333, 2336), c(12, 6), TRUE, 1))
  expect_error(babylonian_date(2334, 12, TRUE, 1), "does not exist")
  expect_error(babylonian_date(2336, 12, TRUE, 1), "does not exist")
  expect_error(babylonian_date(2333, 5, TRUE, 1), "does not exist")
})
