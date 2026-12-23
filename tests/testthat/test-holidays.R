test_that("holidays for several years are the same as for single years", {
  # Several of these have holidays on 31 December
  years <- c(1997, 2006, 2024:2026, 2034, 2073)
  for (holiday in holidays) {
    f <- get(holiday)
    expect_equal(
      vec_data(f(years)),
      unlist(lapply(years, function(year) vec_data(f(year)))),
      info = holiday
    )
  }
})

test_that("no years gives no holidays", {
  for (holiday in holidays) {
    f <- get(holiday)
    expect_no_warning(none <- f(numeric()))
    expect_identical(none, gregorian_date(), info = holiday)
  }
  expect_identical(diwali(numeric(), method = "sunset"), gregorian_date())
})
