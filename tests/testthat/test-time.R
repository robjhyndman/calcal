test_that("time", {
  x <- time_of_day(hour = 1, minute = 2:3, second = c(3.5, 5L))
  expect_equal(vctrs::field(x, "hour"), c(1, 1))
  expect_equal(vctrs::field(x, "minute"), c(2, 3))
  expect_equal(vctrs::field(x, "second"), c(3.5, 5L))
  expect_error(time_of_day(hour = -1, minute = 2, second = 3.5))
  expect_error(time_of_day(hour = 25, minute = 2, second = 3.5))
  expect_error(time_of_day(hour = 1, minute = -1, second = 3.5))
  expect_error(time_of_day(hour = 1, minute = 60, second = 3.5))
  expect_error(time_of_day(hour = 1, minute = 2, second = -1))
})

test_that("as_time_of_day", {
  # Every second of a day
  s <- 0:86399
  x <- as_time_of_day(s / 86400)
  expect_equal(vctrs::field(x, "hour"), s %/% 3600)
  expect_equal(vctrs::field(x, "minute"), (s %/% 60) %% 60)
  expect_equal(vctrs::field(x, "second"), s %% 60)
  expect_equal(format(as_time_of_day(0.7)), "16:48:00.00")
  expect_equal(format(time_of_day(1, 59, 59.999)), "02:00:00.00")
  expect_equal(
    format(time_of_day(1, 2, c(3.5, NA))),
    c("01:02:03.50", "NA:NA:NA")
  )
  expect_error(time_of_day(1, 60, 0), "59")
})
