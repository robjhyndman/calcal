test_that("chinese", {
  expect_equal(
    dragon_festival(2025:2026),
    gregorian_date(2025:2026, c(5, 6), c(31, 19))
  )
  expect_equal(
    chinese_new_year(2025:2026),
    gregorian_date(2025:2026, c(1, 2), c(29, 17))
  )
  expect_equal(
    qing_ming(2025:2026),
    gregorian_date(2025:2026, c(4, 4), c(4, 5))
  )
  expect_equal(
    gregorian_date(2025, 6, 1:10) |>
      as_chinese() |>
      cal_chinese$from_rd() |>
      cal_chinese$to_rd(),
    gregorian_date(2025, 6, 1:10) |> vctrs::vec_data()
  )
})

test_that("japanese", {
  expect_equal(
    gregorian_date(2025, 6, 1:10) |>
      as_japanese() |>
      cal_japanese$from_rd() |>
      cal_japanese$to_rd(),
    gregorian_date(2025, 6, 1:10) |> vctrs::vec_data()
  )
})

test_that("korean", {
  expect_equal(
    gregorian_date(2025, 6, 1:10) |>
      as_korean() |>
      cal_korean$from_rd() |>
      cal_korean$to_rd(),
    gregorian_date(2025, 6, 1:10) |> vctrs::vec_data()
  )
})

test_that("vietnamese", {
  expect_equal(
    gregorian_date(2025, 6, 1:10) |>
      as_vietnamese() |>
      cal_vietnamese$from_rd() |>
      cal_vietnamese$to_rd(),
    gregorian_date(2025, 6, 1:10) |> vctrs::vec_data()
  )
})

test_that("chinese dates before and after 1929", {
  dates <- gregorian_date(c(1920, 2020), 1, 1)
  expect_equal(
    as_chinese(dates),
    c(as_chinese(dates[1]), as_chinese(dates[2]))
  )
  # Hong Kong Observatory conversion tables
  expect_equal(
    as_chinese(dates),
    chinese_date(c(76, 78), c(56, 36), c(11, 12), FALSE, c(11, 7))
  )
  expect_equal(
    chinese_new_year(1927:1931),
    do.call(c, lapply(1927:1931, chinese_new_year))
  )
})
