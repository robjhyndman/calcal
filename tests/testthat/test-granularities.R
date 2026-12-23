test_that("granularities", {
  date <- as.Date("2025-04-26") + 1:7
  expect_equal(granularity_names(as_iso(date)), c("year", "week", "day"))
  expect_equal(granularity_names(as_gregorian(date)), c("year", "month", "day"))
  expect_equal(
    granularity_names(as_roman(date)),
    c("year", "month", "event", "count", "leap_day")
  )
  expect_equal(granularity(as_iso(date), "week"), c(17, rep(18, 6)))
  expect_equal(
    granularity(as_gregorian(date), "month"),
    c(rep(4, 4), rep(5, 3))
  )
  expect_equal(granularity(as_roman(date), "count"), 18:12)
})

test_that("day_of_year and days_remaining", {
  # First and last days of years
  limits <- list(
    list(hebrew_date(5785, 7, 1), hebrew_date(5785, 6, 29)),
    list(as_chinese("2025-01-29"), as_chinese("2026-02-16")),
    list(icelandic_date(2025, 1, 1, 4), icelandic_date(2025, 2, 26, 3)),
    list(as_bahai("2025-03-21"), as_bahai("2026-03-20")),
    list(as_islamic("2025-06-27"), as_islamic("2026-06-16")),
    list(as_iso("2024-12-30"), as_iso("2025-12-28")),
    # No year 0
    list(julian_date(-1, 1, 1), julian_date(-1, 12, 31))
  )
  for (x in limits) {
    expect_equal(day_of_year(x[[1]]), 1)
    expect_equal(days_remaining(x[[2]]), 0)
    expect_equal(day_of_year(x[[2]]), days_remaining(x[[1]]) + 1)
    expect_equal(day_of_year(x[[2]]), as.numeric(x[[2]] - x[[1]]) + 1)
  }
  expect_equal(day_of_year(as_gregorian(c("2024-12-31", NA))), c(366, NA))
  expect_equal(day_of_year(gregorian_date()), numeric())
  expect_error(day_of_year(as_roman("2025-01-01")), "Roman")
  expect_error(day_of_year(as_mayan("2025-01-01")), "years")
})

test_that("weeks are only available for Gregorian and ISO dates", {
  date <- gregorian_date(2025, 1, 1:31)
  expect_equal(week_of_year(as_iso(date)), week_of_year(date))
  expect_error(week_of_month(as_iso(date)), "as_gregorian")
  for (as_other in list(as_hebrew, as_islamic, as_julian, as_chinese)) {
    expect_error(week_of_year(as_other(date)), "as_gregorian")
    expect_error(week_of_month(as_other(date)), "as_gregorian")
  }
})
