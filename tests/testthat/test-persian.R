test_that("persian", {
  expect_equal(
    persian_date(233, 8, 1:10) |>
      cal_persian$from_rd() |>
      cal_persian$to_rd(),
    persian_date(233, 8, 1:10) |> vctrs::vec_data()
  )
  expect_equal(
    persian_date(1404, 1, 1) |> vec_data(),
    gregorian_date(2025, 3, 21) |> vec_data()
  )
  expect_equal(
    apersian_date(1404, 1, 1) |> vec_data(),
    gregorian_date(2025, 3, 20) |> vec_data()
  )
  expect_equal(
    apersian_date(1404, 1, 1) |>
      cal_apersian$from_rd() |>
      cal_apersian$to_rd(),
    739330
  )
})

test_that("persian weekdays", {
  # Saturday to Friday
  week <- gregorian_date(2025, 1, 4:10)
  days <- c(
    "Shanbeh",
    "Yekshanbeh",
    "Dushanbeh",
    "Seshanbeh",
    "Chaharshanbeh",
    "Panjshanbeh",
    "Jomeh"
  )
  expect_equal(day_of_week(as_persian(week)), days)
  expect_equal(day_of_week(as_apersian(week)), days)
})

test_that("persian validation", {
  for (new in list(persian_date, apersian_date)) {
    # Month 12 has 30 days only in years with 366 days
    for (year in 1400:1412) {
      long <- new(year + 1, 1, 1) - new(year, 1, 1) == 366
      if (long) {
        expect_equal(new(year, 12, 30) + 1, new(year + 1, 1, 1))
      } else {
        expect_error(new(year, 12, 30), "leap years")
      }
    }
    expect_equal(new(1403, 6, 31) + 1, new(1403, 7, 1))
    expect_error(new(1403, 7, 31), "first 6 months")
    expect_error(new(0, 1, 1), "year 0")
  }
})
