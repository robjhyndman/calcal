test_that("mayan", {
  expect_equal(
    mayan_date(13, 5, 6, 5, 0:6) |>
      cal_mayan$from_rd() |>
      cal_mayan$to_rd(),
    mayan_date(13, 5, 6, 5, 0:6) |> vctrs::vec_data()
  )
  expect_equal(
    gregorian_date(2012, 12, 21) |> as_mayan(),
    mayan_date(13, 0, 0, 0, 0)
  )
})

test_that("mayan long count place values", {
  expect_equal(
    gregorian_date(2026, 12, 22) |> as_mayan(),
    mayan_date(13, 0, 14, 3, 14)
  )
  expect_equal(
    mayan_date(13, 0, 14, 3, 14) |> as_gregorian(),
    gregorian_date(2026, 12, 22)
  )
  expect_equal(
    cal_mayan$from_rd(vctrs::vec_data(gregorian_date(2026, 12, 22))),
    list(baktun = 13, katun = 0, tun = 14, uinal = 3, kin = 14)
  )
  expect_equal(
    mayan_date(12, 19, 19, 17, 19) |> as_gregorian(),
    gregorian_date(2012, 12, 20)
  )
  expect_equal(
    gregorian_date(2012, 12, 20) |> as_mayan(),
    mayan_date(12, 19, 19, 17, 19)
  )
})

test_that("mayan validation limits", {
  expect_no_error(mayan_date(13, 19, 19, 17, 19))
  expect_error(mayan_date(13, 0, 0, 0, 20), "kin must be between 0 and 19")
  expect_error(mayan_date(13, 0, 0, 18, 0), "uinal must be between 0 and 17")
  expect_error(mayan_date(13, 0, 20, 0, 0), "tun must be between 0 and 19")
  expect_error(mayan_date(13, 20, 0, 0, 0), "katun must be between 0 and 19")
})

test_that("mayan cycles", {
  # The long count starts on 4 Ahau 8 Cumku, and baktun 13 on 4 Ahau 3 Kankin
  x <- as_mayan_round(mayan_date(c(0, 13), 0, 0, 0, 0))
  expect_equal(format(x), c("04-Ahau-08-Cumku", "04-Ahau-03-Kankin"))
  expect_equal(format(as_mayan_haab(x)), c("08-Cumku", "03-Kankin"))
  expect_equal(format(as_mayan_tzolkin(x)), c("04-Ahau", "04-Ahau"))
  expect_equal(format(as_mayan_round(c(NA, 1)))[1], "NA-NA-NA-NA")
})

test_that("mayan cycles give the latest date on or before the reference", {
  rd <- 730000 + 0:400
  haab <- as.list(as_mayan_haab(rd))
  tzolkin <- as.list(as_mayan_tzolkin(rd))
  round <- as.list(as_mayan_round(rd))
  for (ref in list(rd, as_gregorian(rd + 259))) {
    expect_equal(
      vec_data(mayan_haab_date(haab$month, haab$day, ref)),
      rd
    )
    expect_equal(
      vec_data(mayan_tzolkin_date(tzolkin$number, tzolkin$name, ref)),
      rd
    )
    expect_equal(
      vec_data(do.call(mayan_round_date, c(round, list(on_or_before = ref)))),
      rd
    )
  }
  expect_equal(
    vec_data(mayan_haab_date(haab$month, haab$day, rd - 1)),
    rd - 365
  )
  expect_equal(
    vec_data(mayan_tzolkin_date(tzolkin$number, tzolkin$name, rd - 1)),
    rd - 260
  )
  expect_equal(
    vec_data(do.call(mayan_round_date, c(round, list(on_or_before = rd - 1)))),
    rd - 18980
  )
  # One date with several reference dates, and missing values
  expect_equal(
    mayan_haab_date(1, 0, c("2024-12-31", "2025-12-31", NA)) |>
      vec_data() |>
      diff(),
    c(365, NA)
  )
  expect_equal(
    is.na(mayan_haab_date(c(1, NA), 0, "2025-12-31")),
    c(FALSE, TRUE)
  )
})

test_that("mayan cycles need a reference date", {
  expect_error(mayan_haab_date(1, 0), "on_or_before")
  expect_error(mayan_tzolkin_date(4, 20), "on_or_before")
  expect_error(mayan_round_date(4, 20, 18, 8), "on_or_before")
  expect_error(
    new_date(month = 1, day = 0, calendar = cal_mayan_haab),
    "repeat"
  )
})

test_that("mayan cycle validation", {
  expect_error(mayan_haab_date(20, 0, 1), "month must be")
  expect_error(mayan_haab_date(1, 20, 1), "day must be between 0 and 19")
  expect_error(mayan_haab_date(19, 5, 1), "in month 19")
  expect_error(mayan_tzolkin_date(14, 1, 1), "number must be")
  expect_error(mayan_tzolkin_date(1, 21, 1), "name must be")
  expect_error(mayan_round_date(1, 1, 1, 0, 1), "does not exist")
})

test_that("mayan_year_bearer", {
  # Values from the Lisp code
  expect_equal(
    mayan_year_bearer(c(738885, 739250, 739340, 739615, NA)),
    c("Eb", "Caban", "Ik", "Ik", NA)
  )
  # No year bearer in Uayeb
  date <- mayan_haab_date(19, 0:4, "2025-12-31")
  expect_equal(mayan_year_bearer(date), rep(NA_character_, 5))
  expect_equal(mayan_year_bearer(c(date[1] - 1, date[5] + 1)), c("Caban", "Ik"))
})
