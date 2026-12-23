test_that("roman", {
  expect_equal(roman_date(2025, 5, 1, 13, FALSE), as_roman("2025-05-02"))
  expect_error(roman_date(2025, 13, 1))
  expect_equal(as_roman("1990-02-21"), roman_date(1990, 2, 3, 6, FALSE))
})

test_that("roman dates don't use methods for utils::roman", {
  x <- roman_date(2025, 5, 1, 13, FALSE)
  expect_s3_class(x, "roman_date")
  expect_false(inherits(x, "roman"))
  expect_output(print(x), "2025-Apr|2025-May")
  expect_equal(x + 1, as_roman("2025-05-03"))
  expect_equal(x - 1, as_roman("2025-05-01"))
  expect_equal(seq(x, by = 1, length.out = 3), as_roman("2025-05-02") + 0:2)
})
