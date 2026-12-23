test_that("moments before day 0 belong to the day they are in", {
  expect_equal(vec_data(as_gregorian(c(-1.5, -0.5, 0.5))), c(-2, -1, 0))
  expect_equal(vec_data(as_julian(new_rdvec(-0.5, cal_gregorian))), -1)
})

test_that("clock_from_moment", {
  expect_equal(clock_from_moment(1.5), c(12, 0, 0))
  expect_equal(
    clock_from_moment(c(0.5, 3 + 7389 / 86400)),
    rbind(c(12, 0, 0), c(2, 3, 9))
  )
})
