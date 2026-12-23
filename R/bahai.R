# ==============================================================================
# Baha'i Calendar
# ==============================================================================

BAHAI_EPOCH <- 673222 # as.numeric(gregorian_date(1844, MARCH, 21))
AYYAM_I_HA <- 20 # Signifies intercalary period of 4 or 5 days

validate_bahai <- function(date) {
  validate_bahai_ranges(date)
  # Ayyam-i-Ha is at the end of February in the following Gregorian year
  long <- gregorian_leap_year(bahai_gregorian_year(date) + 1)
  if (any(date$month == AYYAM_I_HA & date$day > 4 + long)) {
    stop("Ayyam-i-Ha can only have 4 days, or 5 days in leap years")
  }
}

validate_astro_bahai <- function(date) {
  validate_bahai_ranges(date)
  # Ayyam-i-Ha has 4 or 5 days, depending on the date of the next new year
  validate_exists(
    date,
    date$month == AYYAM_I_HA & date$day > 4,
    astro_bahai_from_fixed,
    fixed_from_astro_bahai
  )
}

validate_bahai_ranges <- function(date) {
  if (any(date$cycle < 1 | date$cycle > 19)) {
    stop("Cycle must be between 1 and 19")
  }
  if (any(date$year < 1 | date$year > 19)) {
    stop("Year must be between 1 and 19")
  }
  if (any(date$month < 1 | date$month > 20)) {
    stop("Month must be between 1 and 20")
  }
  if (any(date$day < 1 | date$day > 19)) {
    stop("Day must be between 1 and 19")
  }
}

# Gregorian year in which Baha'i year starts
bahai_gregorian_year <- function(date) {
  361 *
    (date$major - 1) +
    19 * (date$cycle - 1) +
    date$year -
    1 +
    gregorian_year_from_fixed(BAHAI_EPOCH)
}

format_bahai <- function(x, ...) {
  format_date(
    x,
    month_name = c(
      "Baha",
      "Jalal",
      "Jamal",
      "Azamat",
      "Nur",
      "Rahmat",
      "Kalimat",
      "Kamal",
      "Asma",
      "Izzat",
      "Mashiyyat",
      "Ilm",
      "Qudrat",
      "Qawl",
      "Masail",
      "Sharaf",
      "Sultan",
      "Mulk",
      "Ala",
      "Ayyam-i-Ha"
    )
  )
}

fixed_from_bahai <- function(date) {
  g_year <- bahai_gregorian_year(date)

  # Start of year
  out <- as.numeric(gregorian_date(g_year, MARCH, 20))
  # Add months
  case1 <- date$month == AYYAM_I_HA
  case2 <- date$month == 19
  case3 <- !case1 & !case2 & !is.na(out)
  # 18 months have elapsed
  out[case1 & !is.na(case1)] <- out[case1 & !is.na(case1)] + 342
  # Last month of year. Either a long ayyam-i-ha or an ordinary ayyam-i-ha
  out[case2 & !is.na(case2)] <- out[case2 & !is.na(case2)] +
    346 +
    gregorian_leap_year(g_year[case2 & !is.na(case2)] + 1)
  out[case3 & !is.na(case3)] <- out[case3 & !is.na(case3)] +
    (date$month[case3 & !is.na(case3)] - 1) * 19
  # Add days
  out + date$day
}

bahai_from_fixed <- function(date) {
  date <- vec_data(date)
  g_year <- gregorian_year_from_fixed(date)
  start <- gregorian_year_from_fixed(BAHAI_EPOCH) # 1844

  # Since start of Baha'i calendar
  years <- g_year -
    start -
    (date <= as.numeric(gregorian_date(g_year, MARCH, 20)))

  major <- 1 + years %/% 361
  cycle <- 1 + (years %% 361) %/% 19
  year <- 1 + years %% 19

  days <- date - vec_data(bahai_date(major, cycle, year, 1, 1))
  case1 <- date >= vec_data(bahai_date(major, cycle, year, 19, 1))
  case2 <- !case1 &
    date >= vec_data(bahai_date(major, cycle, year, AYYAM_I_HA, 1))
  month <- 1 + days %/% 19
  month[case1] <- 19
  month[case2] <- AYYAM_I_HA

  day <- date - vec_data(bahai_date(major, cycle, year, month, 1)) + 1

  list(major = major, cycle = cycle, year = year, month = month, day = day)
}

bahai_sunset <- function(date) {
  universal_from_standard(
    sunset_moment(date, BAHAI_LOCATION),
    BAHAI_LOCATION
  )
}

astro_bahai_new_year_on_or_before <- function(date) {
  approx <- estimate_prior_solar_longitude(SPRING, bahai_sunset(date))
  next_value(floor(approx) - 1, function(day) {
    solar_longitude(bahai_sunset(day)) <= SPRING + deg(2)
  })
}

fixed_from_astro_bahai <- function(date) {
  years <- 361 * (date$major - 1) + 19 * (date$cycle - 1) + date$year # Years from epoch

  last <- date$month == 19
  # The last month is counted back from the next new year
  new_year <- astro_bahai_new_year_on_or_before(
    BAHAI_EPOCH + floor(MEAN_TROPICAL_YEAR * (years - 0.5 + last))
  )
  start <- (date$month - 1) * 19 - 1
  start[which(last)] <- -20
  # Intercalary month, between 18th & 19th
  start[which(date$month == AYYAM_I_HA)] <- 341
  new_year + start + date$day
}

astro_bahai_from_fixed <- function(date) {
  date <- vec_data(date)
  new_year <- astro_bahai_new_year_on_or_before(date)
  years <- round((new_year - BAHAI_EPOCH) / MEAN_TROPICAL_YEAR)
  major <- 1 + years %/% 361
  cycle <- 1 + (years %% 361) %/% 19
  year <- 1 + years %% 19

  days <- date - new_year
  month <- 1 + days %/% 19
  day <- 1 + days %% 19
  # Days since the start of the last month
  last <- date -
    fixed_from_astro_bahai(
      list(major = major, cycle = cycle, year = year, month = 19, day = 1)
    )
  case1 <- which(last >= 0)
  case2 <- which(last < 0 & days >= 342)
  month[case1] <- 19
  day[case1] <- last[case1] + 1
  month[case2] <- AYYAM_I_HA
  day[case2] <- days[case2] - 341

  list(major = major, cycle = cycle, year = year, month = month, day = day)
}

#' @rdname new_calendar
#' @format NULL
#' @export
cal_bahai <- new_calendar(
  "bahai",
  "Bah",
  c("major", "cycle", "year", "month", "day"),
  validate_bahai,
  format_bahai,
  bahai_from_fixed,
  fixed_from_bahai
)

#' @rdname new_calendar
#' @format NULL
#' @export
cal_astro_bahai <- new_calendar(
  "astro_bahai",
  "ABah",
  c("major", "cycle", "year", "month", "day"),
  validate_astro_bahai,
  format_bahai,
  astro_bahai_from_fixed,
  fixed_from_astro_bahai
)

#' Bahá'í calendar dates
#'
#' The Bahá'í calendar is a solar calendar used in the Bahá'í faith comprising 18 months, with four or five
#' intercalary days each year (Ayyám-i-Há, specified as month 20). There are two versions.
#'
#' * `bahai_date()` and `as_bahai()` use the arithmetic version, followed in Western
#'   countries before 2015, in which each year starts on 21 March on the Gregorian calendar.
#' * `astro_bahai_date()` and `as_astro_bahai()` use the astronomical version, followed
#'   by all Bahá'ís since 21 March 2015. Each year starts on the day (from sunset to
#'   sunset) containing the northern Spring equinox in Tehran.
#'
#' @section Accuracy:
#' In 2026, the equinox was within a minute of sunset in Tehran. The official new year was
#' 21 March, but the calculation gives 20 March, so astronomical dates from
#' 1 March 2026 to 1 March 2027 are a day ahead of the official calendar.
#'
#' @rdname bahai
#' @param major A numeric vector of major periods
#' @param cycle A numeric vector of cycles
#' @param year A numeric vector of years within the cycles
#' @param month A numeric vector of months
#' @param day A numeric vector of days
#' @return A bahai vector object
#' @seealso [cal_bahai], [cal_astro_bahai], [bahai_new_year]
#' @examples
#' tibble::tibble(
#'   gregorian = gregorian_date(2025, 2, 15) + 0:30,
#'   bahai = as_bahai(gregorian),
#'   astro_bahai = as_astro_bahai(gregorian)
#' )
#' bahai_date(1, 10, 11, 3, 5:7)
#' @export
bahai_date <- function(
  major = integer(),
  cycle = integer(),
  year = integer(),
  month = integer(),
  day = integer()
) {
  new_date(
    major = major,
    cycle = cycle,
    year = year,
    month = month,
    day = day,
    calendar = cal_bahai
  )
}

#' @rdname bahai
#' @param date A numeric vector of dates
#' @export
as_bahai <- function(date) {
  as_date(date, calendar = cal_bahai)
}

#' @rdname bahai
#' @export
astro_bahai_date <- function(
  major = integer(),
  cycle = integer(),
  year = integer(),
  month = integer(),
  day = integer()
) {
  new_date(
    major = major,
    cycle = cycle,
    year = year,
    month = month,
    day = day,
    calendar = cal_astro_bahai
  )
}

#' @rdname bahai
#' @export
as_astro_bahai <- function(date) {
  as_date(date, calendar = cal_astro_bahai)
}

#' Bahá'í holidays
#'
#' Dates are returned as Gregorian dates. `bahai_new_year()` gives the new year on the
#' arithmetic Bahá'í calendar, which is always 21 March. The other functions use the
#' astronomical calendar, followed since 2015. See [astro_bahai_date()].
#'
#' @param year The year on the Gregorian calendar
#' @return A vector of dates on the Gregorian calendar
#' @seealso [bahai_date], [astro_bahai_date]
#' @examples
#' tibble::tibble(
#'   year = 2025:2030,
#'   new_year = bahai_new_year(year),
#'   naw_ruz = naw_ruz(year),
#'   ridvan = feast_of_ridvan(year),
#'   birth_bab = birth_of_the_bab(year)
#' )
#' @export
bahai_new_year <- function(year) {
  gregorian_date(year, MARCH, 21)
}

#' @rdname bahai_new_year
#' @export
naw_ruz <- function(year) {
  astro_bahai_new_year_on_or_before(gregorian_new_year(year + 1)) |>
    as_gregorian()
}

#' @rdname bahai_new_year
#' @export
feast_of_ridvan <- function(year) {
  naw_ruz(year) + 31
}

#' @rdname bahai_new_year
#' @export
birth_of_the_bab <- function(year) {
  ny <- naw_ruz(year)
  set1 <- bahai_sunset(ny)
  m1 <- nth_new_moon(new_moon_at_or_after(set1))
  m8 <- nth_new_moon(new_moon_at_or_after(m1 + 190))
  day <- fixed_from_moment(m8)
  set8 <- bahai_sunset(day)
  as_gregorian(day + 1 + (m8 >= set8))
}

#' @export
day_of_week.bahai <- function(date, ...) {
  dow <- day_of_week_from_fixed(date) + 1
  c(
    "Jamal",
    "Kamal",
    "Fidal",
    "'Idal",
    "Istijlal",
    "Istiqlal",
    "Jalal"
  )[dow]
}

#' @export
day_of_week.astro_bahai <- day_of_week.bahai
