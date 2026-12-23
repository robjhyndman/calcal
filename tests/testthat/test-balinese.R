test_that("balinese", {
  dates <- gregorian_date(2025, 6, 15:16) |> vctrs::vec_data()
  bdates <- as_balinese(dates) |> as.list()
  expect_equal(bdates$luang, c(FALSE, FALSE))
  expect_equal(bdates$dwiwara, c(1, 1))
  expect_equal(bdates$triwara, c(1, 2))
  expect_equal(bdates$caturwara, c(1, 2))
  expect_equal(bdates$pancawara, c(3, 4))
  expect_equal(bdates$sadwara, c(1, 2))
  expect_equal(bdates$saptawara, c(1, 2))
  expect_equal(bdates$asatawara, c(5, 6))
  expect_equal(bdates$sangawara, c(7, 8))
  expect_equal(bdates$dasawara, c(3, 9))
  # Tumpek
  tumpek2025 <- tumpek(2025)
  expect_equal(diff(tumpek2025), rep(35, 9))
  expect_equal(tumpek2025[1], gregorian_date(2025, 1, 18))
  # Kajeng Keliwon
  kk2025 <- kajeng_keliwon(2025)
  expect_equal(diff(kk2025), rep(15, 24))
  expect_equal(kk2025[1], gregorian_date(2025, 1, 3))
})

test_that("Gregorian years include 31 December but not 1 January", {
  # Every year from 1950 to 2050
  years <- 1950:2050
  for (f in list(kajeng_keliwon, tumpek, unlucky_fridays, sacred_wednesdays)) {
    expect_equal(do.call(c, lapply(years, f)), f(years))
  }
  expect_true(any(
    kajeng_keliwon(years) %in% gregorian_date(years, 12, 31)
  ))
})

test_that("balinese validation", {
  # All 210 days in the cycle are valid
  parts <- cal_balinese$from_rd(739000:739209)
  attr(parts, "fixed") <- NULL
  expect_no_error(cal_balinese$validate_granularities(parts))
  rd <- suppressWarnings(vec_data(as_date(parts, cal_balinese)))
  expect_equal(diff(sort(rd)), rep(1, 209))
  expect_equal((rd - 739000:739209) %% 210, rep(0, 210))
  # Changing any one week gives a date that does not exist
  limits <- list(0:1, 1:2, 1:3, 1:4, 1:5, 1:6, 1:7, 1:8, 1:9, 0:9)
  for (i in seq_along(parts)) {
    bad <- lapply(parts, `[`, 1)
    bad[[i]] <- setdiff(limits[[i]], bad[[i]])[1]
    expect_error(as_date(bad, cal_balinese), "does not exist")
  }
})

test_that("balinese reference dates", {
  rd <- 739000:739209
  parts <- cal_balinese$from_rd(rd)
  bali <- function(ref) {
    vec_data(do.call(balinese_date, c(parts, list(on_or_before = ref))))
  }
  expect_no_warning(on <- bali(as_gregorian(rd)))
  expect_equal(on, rd)
  expect_equal(bali(as_gregorian(rd + 209)), rd)
  expect_equal(bali(as_gregorian(rd - 1)), rd - 210)
  # RD 738994 is part way through the previous cycle
  expect_equal(bali("2024-04-18"), rd - 210 * (1 + (rd - 210 > 738994)))
  expect_warning(bali(NULL), "on_or_before")
})

test_that("balinese format", {
  # Saraswati, Pagerwesi, Galungan and Kuningan
  dates <- gregorian_date(2025, c(2, 2, 4, 5), c(8, 12, 23, 3))
  expect_equal(
    format(as_balinese(dates)),
    c(
      "Saniscara-Umanis-Watugunung",
      "Buda-Keliwon-Sinta",
      "Buda-Keliwon-Dunggulan",
      "Saniscara-Keliwon-Kuningan"
    )
  )
  expect_equal(format(as_balinese(NA_real_)), "NA-NA-NA")
  # Every day of the cycle has a different name
  expect_length(unique(format(as_balinese(739000:739209))), 210)
})
