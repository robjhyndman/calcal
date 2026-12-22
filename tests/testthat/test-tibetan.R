test_that("tibetan", {
  expect_equal(
    tibetan_date(2152, 4, FALSE, 1:30, FALSE) |>
      cal_tibetan$from_rd() |>
      cal_tibetan$to_rd(),
    tibetan_date(2152, 4, FALSE, 1:30, FALSE) |> vctrs::vec_data()
  )
  # New year
  expect_equal(
    tibetan_new_year(2025:2026),
    gregorian_date(2025:2026, 2, c(28, 18))
  )
})

test_that("tibetan month names", {
  # Saga Dawa
  expect_equal(
    format(as_tibetan(gregorian_date(2026, 5, 31))),
    "2153-saga-15"
  )
  # Losar
  expect_equal(format(as_tibetan(losar(2153))), "2153-mchu-1")
  # Last month
  expect_equal(
    format(tibetan_date(2153, 12, FALSE, 1, FALSE)),
    "2153-rgyal-1"
  )
})
