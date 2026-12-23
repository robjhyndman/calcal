test_that("moments before day 0 belong to the day they are in", {
  expect_equal(vec_data(as_gregorian(c(-1.5, -0.5, 0.5))), c(-2, -1, 0))
  expect_equal(vec_data(as_julian(new_rdvec(-0.5, cal_gregorian))), -1)
})
