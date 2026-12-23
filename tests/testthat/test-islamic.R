test_that("islamic", {
  expect_equal(islamic_date(1446, 7, 1), as_islamic("2025-01-01"))
  expect_equal(
    as.Date(as_gregorian(islamic_date(1446, 7, 1))),
    as.Date("2025-01-01")
  )
  expect_equal(
    vec_data(islamic_date(1446, 7, 1)),
    vec_data(gregorian_date(2025, 1, 1))
  )
  expect_error(islamic_date(1446, 13, 1))
  expect_error(islamic_date(2025, 2, 31))

  # Holidays
  expect_equal(
    islamic_new_year(2025:2026),
    as_gregorian(c("2025-06-27", "2026-06-17"))
  )
  expect_equal(
    mawlid(2025:2026),
    as_gregorian(c("2025-09-05", "2026-08-26"))
  )
  expect_equal(
    ramadan(2025:2026),
    as_gregorian(c("2025-03-01", "2026-02-18"))
  )
  expect_equal(
    eid_al_fitr(2025:2026),
    as_gregorian(c("2025-03-31", "2026-03-20"))
  )
  expect_equal(
    eid_al_adha(2025:2026),
    as_gregorian(c("2025-06-07", "2026-05-27"))
  )
})


test_that("oislamic", {
  expect_equal(oislamic_date(1446, 6, 30), as_oislamic("2025-01-01"))
  expect_equal(
    as.Date(as_gregorian(oislamic_date(1446, 6, 30))),
    as.Date("2025-01-01")
  )
  expect_equal(
    vec_data(oislamic_date(1446, 6, 30)),
    vec_data(gregorian_date(2025, 1, 1))
  )
  expect_error(oislamic_date(1446, 13, 1))
  expect_error(oislamic_date(2025, 2, 31))
})

test_that("saudi", {
  expect_equal(saudi_date(1446, 7, 1), as_saudi("2025-01-01"))
  expect_equal(
    as.Date(as_gregorian(saudi_date(1446, 7, 1))),
    as.Date("2025-01-01")
  )
  expect_equal(
    vec_data(saudi_date(1446, 7, 1)),
    vec_data(gregorian_date(2025, 1, 1))
  )
  expect_error(saudi_date(1446, 13, 1))
  expect_error(saudi_date(2025, 2, 31))
})

test_that("holidays on 31 December are included", {
  dec31 <- function(year) gregorian_date(year, 12, 31)
  expect_true(dec31(1997) %in% ramadan(1997))
  expect_true(dec31(2006) %in% eid_al_adha(2006))
  expect_true(dec31(2073) %in% islamic_new_year(2073))
  expect_length(islamic_new_year(2074), 1)
})

test_that("islamic validation", {
  # 1445 is a leap year
  expect_equal(islamic_date(1445, 12, 30) + 1, islamic_date(1446, 1, 1))
  expect_equal(islamic_date(1446, 12, 29) + 1, islamic_date(1447, 1, 1))
  expect_error(islamic_date(1446, 12, 30), "29 days")
  expect_error(islamic_date(1446, 2, 30), "29 days")
  # All valid dates are accepted, but only existing 30th days
  for (cal in list(cal_oislamic, cal_saudi)) {
    rd <- 739000:739400
    parts <- cal$from_rd(rd)
    expect_equal(vec_data(as_date(parts, cal)), rd)
    # Lengths of complete months
    lengths <- parts$day[which(diff(parts$day) < 0)]
    expect_setequal(lengths, 29:30)
    short <- which(parts$day == 29 & c(diff(parts$day) < 0, FALSE))[1]
    bad <- lapply(parts, `[`, short)
    bad$day <- 30
    expect_error(as_date(bad, cal), "does not exist")
  }
})

test_that("alternative observational months have at most 30 days", {
  # Values from the Lisp code, for a month with 31 days
  rd <- 658042:658045
  expect_equal(
    as_oislamic(rd),
    oislamic_date(1217, c(4, 4, 5, 5), c(30, 31, 1, 2))
  )
  expect_equal(
    as_alt_oislamic(rd),
    alt_oislamic_date(1217, c(4, 5, 5, 5), c(30, 1, 2, 3))
  )
  expect_error(alt_oislamic_date(1217, 4, 31), "does not exist")
  expect_equal(
    as_ohebrew(rd),
    ohebrew_date(5562, c(5, 5, 6, 6), c(30, 31, 1, 2))
  )
  expect_equal(
    as_alt_ohebrew(rd),
    alt_ohebrew_date(5562, c(5, 6, 6, 6), c(30, 1, 2, 3))
  )
  expect_error(alt_ohebrew_date(5562, 5, 31), "does not exist")
})
