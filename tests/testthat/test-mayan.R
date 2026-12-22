test_that("mayan", {
  expect_equal(
    mayan_date(13, 5, 6, 5, 0:6) |>
      cal_mayan$from_rd() |>
      cal_mayan$to_rd(),
    mayan_date(13, 5, 6, 5, 0:6) |> vctrs::vec_data()
  )
  expect_equal(
    gregorian_date(2012, 12, 21) |> as_mayan(),
    mayan_date(13, 0, 0, 0, 0)
  )
})

test_that("mayan long count place values", {
  expect_equal(
    gregorian_date(2026, 12, 22) |> as_mayan(),
    mayan_date(13, 0, 14, 3, 14)
  )
  expect_equal(
    mayan_date(13, 0, 14, 3, 14) |> as_gregorian(),
    gregorian_date(2026, 12, 22)
  )
  expect_equal(
    cal_mayan$from_rd(vctrs::vec_data(gregorian_date(2026, 12, 22))),
    list(baktun = 13, katun = 0, tun = 14, uinal = 3, kin = 14)
  )
  expect_equal(
    mayan_date(12, 19, 19, 17, 19) |> as_gregorian(),
    gregorian_date(2012, 12, 20)
  )
  expect_equal(
    gregorian_date(2012, 12, 20) |> as_mayan(),
    mayan_date(12, 19, 19, 17, 19)
  )
})

test_that("mayan validation limits", {
  expect_no_error(mayan_date(13, 19, 19, 17, 19))
  expect_error(mayan_date(13, 0, 0, 0, 20), "kin must be between 0 and 19")
  expect_error(mayan_date(13, 0, 0, 18, 0), "uinal must be between 0 and 17")
  expect_error(mayan_date(13, 0, 20, 0, 0), "tun must be between 0 and 19")
  expect_error(mayan_date(13, 20, 0, 0, 0), "katun must be between 0 and 19")
})
