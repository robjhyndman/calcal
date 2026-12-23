test_that("bahai", {
  expect_equal(
    bahai_date(1, 10, 11, 3, 5:10) |>
      cal_bahai$from_rd() |>
      cal_bahai$to_rd(),
    bahai_date(1, 10, 11, 3, 5:10) |> vctrs::vec_data()
  )
})

test_that("bahai_new_year", {
  expect_equal(
    bahai_new_year(2023:2027),
    gregorian_date(2023:2027, MARCH, 21)
  )
  expect_equal(
    bahai_new_year(2023:2027) |> as_bahai(),
    bahai_date(1, 10, 9:13, 1, 1)
  )
  expect_equal(
    naw_ruz(2023:2027),
    gregorian_date(2023:2027, MARCH, c(21, 20, 20, 20, 21))
  )
  # value for 2026 is different from official value.
  # Seems to be to do with solar_longitude calculation being
  # very close to the boundary (360|0).
  expect_equal(
    birth_of_the_bab(2023:2027),
    gregorian_date(2023:2027, c(10, 11, 10, 11, 10), c(16, 2, 22, 10, 30))
  )
})

test_that("bahai validation", {
  # Years starting in March 2023 and March 2024
  expect_equal(bahai_date(1, 10, 9, 20, 5) + 1, bahai_date(1, 10, 9, 19, 1))
  expect_equal(bahai_date(1, 10, 10, 20, 4) + 1, bahai_date(1, 10, 10, 19, 1))
  expect_error(bahai_date(1, 10, 9, 20, 6), "Ayyam-i-Ha")
  expect_error(bahai_date(1, 10, 10, 20, 5), "Ayyam-i-Ha")
  expect_error(bahai_date(1, 20, 10, 1, 1), "Cycle")
  expect_error(bahai_date(1, 10, 10, 21, 1), "between 1 and 20")
})

test_that("fixed_from_astro_bahai", {
  # Values from the Lisp code
  parts <- list(
    major = c(1, 1, 1, 1, 1, 1),
    cycle = c(10, 10, 10, 10, 10, 10),
    year = c(8, 7, 8, 7, 7, 8),
    month = c(20, 19, 19, 9, 18, 1),
    day = c(2, 6, 15, 14, 13, 4)
  )
  expect_equal(
    fixed_from_astro_bahai(parts),
    c(738578, 738221, 738595, 738034, 738204, 738238)
  )
})

test_that("astro_bahai", {
  # New year is 20 March in 2025, and 21 March on the arithmetic calendar
  expect_equal(as_astro_bahai("2025-03-20"), astro_bahai_date(1, 10, 11, 1, 1))
  expect_equal(as_bahai("2025-03-20"), bahai_date(1, 10, 10, 19, 19))
  expect_equal(
    as_astro_bahai(naw_ruz(2015:2064)),
    astro_bahai_date(1, 10 + 0:49 %/% 19, 1 + 0:49 %% 19, 1, 1)
  )
  expect_equal(is.na(as_astro_bahai(c("2025-03-20", NA))), c(FALSE, TRUE))
  # Years starting on 20 March 2017 and 21 March 2018
  expect_equal(
    astro_bahai_date(1, 10, 3, 20, 5) + 1,
    astro_bahai_date(1, 10, 3, 19, 1)
  )
  expect_error(astro_bahai_date(1, 10, 4, 20, 5), "does not exist")
  expect_error(astro_bahai_date(1, 10, 3, 20, 6), "does not exist")
  expect_equal(
    day_of_week(as_astro_bahai("2025-03-20")),
    day_of_week(as_bahai("2025-03-20"))
  )
})
