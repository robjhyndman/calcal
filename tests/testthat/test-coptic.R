test_that("coptic", {
  expect_equal(
    coptic_date(2774, 3, 1:10) |>
      cal_coptic$from_rd() |>
      cal_coptic$to_rd(),
    coptic_date(2774, 3, 1:10) |> vctrs::vec_data()
  )
})

test_that("ethiopic", {
  expect_equal(
    ethiopic_date(1474, 3, 1:10) |>
      cal_ethiopic$from_rd() |>
      cal_ethiopic$to_rd(),
    ethiopic_date(1474, 3, 1:10) |> vctrs::vec_data()
  )
})

test_that("coptic and ethiopic validation", {
  for (new in list(coptic_date, ethiopic_date)) {
    # 1739 is a leap year
    expect_equal(new(1739, 13, 6) + 1, new(1740, 1, 1))
    expect_equal(new(1740, 13, 5) + 1, new(1741, 1, 1))
    expect_error(new(1739, 13, 7), "13th month")
    expect_error(new(1739:1740, 13, 6), "13th month")
  }
})

test_that("coptic months have distinct abbreviations", {
  expect_match(format(coptic_date(1741, c(2, 10), 1)), "Paop|Paon")
  expect_length(unique(format(coptic_date(1741, 1:13, 1))), 13)
})
