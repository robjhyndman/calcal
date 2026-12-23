test_that("akan", {
  # First day of the cycle, a Wednesday
  expect_equal(format(as_akan(c(38, NA))), c("Nwona-Wukuo", "NA-NA"))
  week <- gregorian_date(2025, 1, 1:7)
  expect_equal(day_of_week(week[1]), "Wednesday")
  expect_equal(granularity(as_akan(week), "stem"), 1:7)
  # Every combination occurs once in each cycle
  dates <- expand.grid(prefix = 1:6, stem = 1:7)
  x <- akan_date(dates$prefix, dates$stem, "2025-12-31")
  end <- vec_data(as_gregorian("2025-12-31"))
  expect_equal(sort(vec_data(x)), end - 41:0)
  parts <- as.list(as_akan(vec_data(x)))
  expect_equal(parts$prefix, dates$prefix)
  expect_equal(parts$stem, dates$stem)
})

test_that("akan validation", {
  expect_error(akan_date(1, 1), "on_or_before")
  expect_error(akan_date(7, 1, 1), "prefix must be")
  expect_error(akan_date(1, 8, 1), "stem must be")
})
