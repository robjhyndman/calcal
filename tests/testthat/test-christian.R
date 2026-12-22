test_that("christian", {
  expect_equal(christmas(2025), gregorian_date(2025, 12, 25))
  expect_equal(advent(2025), gregorian_date(2025, 11, 30))
  expect_equal(epiphany(2025), gregorian_date(2025, 1, 5))
  expect_equal(orthodox_christmas(2025), gregorian_date(2025, 1, 7))
  expect_equal(orthodox_christmas(1100), gregorian_date())
  expect_equal(easter(2025), gregorian_date(2025, 4, 20))
  expect_equal(astronomical_easter(2025), gregorian_date(2025, 4, 20))
  expect_equal(orthodox_easter(2025), gregorian_date(2025, 4, 20))
  expect_equal(pentecost(2025), gregorian_date(2025, 6, 8))
  expect_equal(easter(40), gregorian_date(40, 4, 15))
  expect_equal(orthodox_easter(40), gregorian_date(40, 4, 15))
  expect_equal(astronomical_easter(40), gregorian_date(40, 4, 15))
})

test_that("astronomical_easter is vectorised", {
  # World Council of Churches astronomical dates
  expect_equal(
    astronomical_easter(c(2019, 2024, 2025)),
    gregorian_date(c(2019, 2024, 2025), c(3, 3, 4), c(24, 31, 20))
  )
  years <- 2001:2025
  expect_equal(
    astronomical_easter(years),
    do.call(c, lapply(years, astronomical_easter))
  )
  expect_equal(
    astronomical_easter(c(2024, NA, 2025)),
    gregorian_date(c(2024, NA, 2025), c(3, NA, 4), c(31, NA, 20))
  )
})
