test_that("aztec dates", {
  # Caso's correlation
  date <- julian_date(1521, 8, 13)
  expect_equal(format(as_aztec_xihuitl(date)), "02-Xocotlhuetzi")
  expect_equal(format(as_aztec_tonalpohualli(date)), "01-Coatl")
  expect_equal(format(as_aztec_round(date)), "01-Coatl-02-Xocotlhuetzi")
  expect_equal(format(as_aztec_round(c(NA, 1)))[1], "NA-NA-NA-NA")
})

test_that("aztec dates are the latest on or before the reference", {
  rd <- 730000 + 0:400
  cals <- list(
    list(cal_aztec_xihuitl, aztec_xihuitl_date, 365),
    list(cal_aztec_tonalpohualli, aztec_tonalpohualli_date, 260),
    list(cal_aztec_round, aztec_round_date, 18980)
  )
  for (cal in cals) {
    parts <- as.list(as_date(rd, cal[[1]]))
    find <- function(ref) {
      vec_data(do.call(cal[[2]], c(parts, list(on_or_before = ref))))
    }
    expect_equal(find(rd), rd)
    expect_equal(find(as_gregorian(rd + cal[[3]] - 1)), rd)
    expect_equal(find(rd - 1), rd - cal[[3]])
  }
})

test_that("aztec validation", {
  expect_error(aztec_xihuitl_date(1, 1), "on_or_before")
  expect_error(aztec_xihuitl_date(20, 1, 1), "month must be")
  expect_error(aztec_xihuitl_date(1, 0, 1), "day must be between 1 and 20")
  expect_error(aztec_xihuitl_date(19, 6, 1), "in month 19")
  expect_error(aztec_tonalpohualli_date(14, 1, 1), "number must be")
  expect_error(aztec_tonalpohualli_date(1, 21, 1), "name must be")
  expect_error(aztec_round_date(1, 6, 11, 2, 1), "does not exist")
})

test_that("aztec_xiuhmolpilli", {
  # The Spanish arrived in 1 Acatl, and Tenochtitlan fell in 3 Calli
  expect_equal(
    aztec_xiuhmolpilli(julian_date(1519:1521, 8, 13)),
    c("1-Acatl", "2-Tecpatl", "3-Calli")
  )
  # No name in Nemontemi
  date <- aztec_xihuitl_date(19, 1:5, "2025-12-31")
  expect_equal(aztec_xiuhmolpilli(date), rep(NA_character_, 5))
  expect_false(anyNA(aztec_xiuhmolpilli(c(date[1] - 1, date[5] + 1))))
  expect_equal(aztec_xiuhmolpilli(NA_real_), NA_character_)
})
