test_that("us_holidays", {
  expect_equal(us_independence_day(2025), gregorian_date(2025, 7, 4))
  expect_equal(us_labor_day(2025), gregorian_date(2025, 9, 1))
  expect_equal(us_memorial_day(2025), gregorian_date(2025, 5, 26))
  expect_equal(us_election_day(2025), gregorian_date(2025, 11, 4))
  expect_equal(us_daylight_saving_start(2025), gregorian_date(2025, 3, 9))
  expect_equal(us_daylight_saving_end(2025), gregorian_date(2025, 11, 2))
})

test_that("holidays based on the nth weekday work for several years", {
  years <- 2024:2026
  expect_equal(us_labor_day(years), gregorian_date(years, 9, c(2, 1, 7)))
  expect_equal(us_memorial_day(years), gregorian_date(years, 5, c(27, 26, 25)))
  expect_equal(us_election_day(years), gregorian_date(years, 11, c(5, 4, 3)))
  expect_equal(
    us_daylight_saving_start(years),
    gregorian_date(years, 3, c(10, 9, 8))
  )
  expect_equal(
    us_daylight_saving_end(years),
    gregorian_date(years, 11, c(3, 2, 1))
  )
  expect_equal(epiphany(years), gregorian_date(years, 1, c(7, 5, 4)))
})

test_that("only requested years are returned", {
  fns <- list(
    new_moons,
    full_moons,
    unlucky_fridays,
    sacred_wednesdays,
    kajeng_keliwon,
    tumpek
  )
  for (f in fns) {
    expect_equal(f(c(2020, 2025)), c(f(2020), f(2025)))
  }
})
