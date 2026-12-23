# Compare with output from the original Lisp code.
# The files are created by fixtures/lisp-fixtures.lisp

read_lisp_calendar <- function(name, cal) {
  lisp <- lisp_calendars[lisp_calendars$calendar == name, ]
  if (name == "korean") {
    # The Lisp code uses Chinese cycles
    lisp$V2 <- korean_year(lisp$V1, lisp$V2)
    lisp$V1 <- NULL
  }
  parts <- as.list(lisp[2 + seq_along(cal$granularities)])
  names(parts) <- cal$granularities
  if (name %in% c("bahai", "astro_bahai")) {
    parts$month[parts$month == 0] <- AYYAM_I_HA
  } else if (name == "icelandic") {
    # Seasons are angles in the Lisp code
    parts$season <- ifelse(parts$season == 90, iSUMMER, iWINTER)
  }
  list(rd = lisp$rd, parts = parts)
}

lisp_calendars <- utils::read.csv(
  test_path("fixtures", "lisp-calendars.csv"),
  header = FALSE,
  col.names = c("calendar", "rd", paste0("V", 1:10))
)

test_that("calendars match the Lisp code in both directions", {
  calendars <- mget(
    ls(asNamespace("calcal"), pattern = "^cal_"),
    envir = asNamespace("calcal")
  )
  names(calendars) <- sub("cal_", "", names(calendars))
  expect_setequal(names(calendars), lisp_calendars$calendar)
  for (name in names(calendars)) {
    cal <- calendars[[name]]
    lisp <- read_lisp_calendar(name, cal)
    expect_equal(
      lapply(as.list(as_date(lisp$rd, cal)), as.numeric),
      lapply(lisp$parts, as.numeric),
      info = name
    )
    constructor <- get(paste0(name, "_date"))
    if ("on_or_before" %in% names(formals(constructor))) {
      # Dates repeat, so a reference date is needed
      args <- c(lisp$parts, list(on_or_before = lisp$rd))
      date <- do.call(constructor, args)
    } else {
      date <- as_date(lisp$parts, cal)
    }
    expect_equal(vec_data(date), lisp$rd, info = name)
  }
})

test_that("holidays match the Lisp code", {
  lisp <- utils::read.csv(
    test_path("fixtures", "lisp-holidays.csv"),
    header = FALSE,
    col.names = c("holiday", "year", "rd")
  )
  # Some holidays fall on 31 December
  expect_true(vec_data(gregorian_date(1997, 12, 31)) %in% lisp$rd)
  expect_setequal(holidays, lisp$holiday)
  for (holiday in holidays) {
    dates <- lisp[lisp$holiday == holiday, ]
    expect_equal(
      vec_data(get(holiday)(unique(dates$year))),
      dates$rd,
      info = holiday
    )
  }
})
