# ==============================================================================
# Astronomical Hindu Calendars
# ==============================================================================

# These differ from Calendrica 4.0 by using universal time, and the same
# depression angle for sunrise and sunset. See item 15 of the errata at
# https://www.cs.tau.ac.il/~nachum/calendar-book/fourth-edition/errors.pdf

astro_hindu_sunrise <- function(date) {
  # Per Lahiri, rounded to the nearest minute
  rise <- dawn(date, HINDU_LOCATION, angle(0, 47, 0))
  universal_from_standard(round(rise * 1440) / 1440, HINDU_LOCATION)
}

astro_hindu_sunset <- function(date) {
  universal_from_standard(
    dusk(date, HINDU_LOCATION, angle(0, 47, 0)),
    HINDU_LOCATION
  )
}

astro_hindu_calendar_year <- function(tee) {
  round(
    (tee - HINDU_EPOCH) /
      MEAN_SIDEREAL_YEAR -
      sidereal_solar_longitude(tee) / deg(360)
  )
}

astro_lunar_day_from_moment <- function(tee) {
  1 + lunar_phase(tee) %/% deg(12)
}

astro_hindu_solar_from_fixed <- function(date) {
  hindu_solar_parts(
    date,
    critical = astro_hindu_sunset,
    longitude = sidereal_solar_longitude,
    calendar_year = astro_hindu_calendar_year
  )
}

fixed_from_astro_hindu_solar <- function(s_date) {
  hindu_solar_rd(
    s_date,
    critical = astro_hindu_sunset,
    longitude = sidereal_solar_longitude,
    year_length = MEAN_SIDEREAL_YEAR
  )
}

astro_hindu_lunar_from_fixed <- function(date) {
  hindu_lunar_parts(
    date,
    sunrise = astro_hindu_sunrise,
    lunar_day = astro_lunar_day_from_moment,
    new_moons = function(tee) {
      n <- new_moon_before(tee)
      list(last = nth_new_moon(n), following = nth_new_moon(n + 1))
    },
    longitude = sidereal_solar_longitude,
    calendar_year = astro_hindu_calendar_year
  )
}

fixed_from_astro_hindu_lunar <- function(l_date) {
  hindu_lunar_rd(
    l_date,
    sunrise = astro_hindu_sunrise,
    lunar_day = astro_lunar_day_from_moment,
    longitude = sidereal_solar_longitude,
    year_length = MEAN_SIDEREAL_YEAR,
    from_fixed = astro_hindu_lunar_from_fixed
  )
}

validate_astro_hindu_solar <- function(date) {
  validate_solar(
    date,
    astro_hindu_solar_from_fixed,
    fixed_from_astro_hindu_solar
  )
}

validate_astro_hindu_lunar <- function(date) {
  validate_lunar(
    date,
    astro_hindu_lunar_from_fixed,
    fixed_from_astro_hindu_lunar
  )
}

#' @rdname new_calendar
#' @format NULL
#' @export
cal_astro_hindu_solar <- new_calendar(
  "astro_hindu_solar",
  "AHinS",
  c("year", "month", "day"),
  validate_astro_hindu_solar,
  format_hindu_solar,
  astro_hindu_solar_from_fixed,
  fixed_from_astro_hindu_solar
)

#' @rdname new_calendar
#' @format NULL
#' @export
cal_astro_hindu_lunar <- new_calendar(
  "astro_hindu_lunar",
  "AHinL",
  c("year", "month", "leap_month", "day", "leap_day"),
  validate_astro_hindu_lunar,
  format_hindu_lunar,
  astro_hindu_lunar_from_fixed,
  fixed_from_astro_hindu_lunar
)

#' Astronomical Hindu solar and lunar calendar dates
#'
#' These are versions of the Hindu solar and lunar calendars based on modern
#' astronomical calculations of the positions of the sun and moon, rather than
#' the traditional methods used by [hindu_solar_date()] and [hindu_lunar_date()].
#' The solar calendar follows the Tamil rule, where a month begins on the day
#' that the sun enters a sign of the zodiac before sunset.
#' The lunar calendar uses months that begin at the new moon.
#' Years are numbered using the Saka era for the solar calendar, and the Vikrama
#' era for the lunar calendar. All calculations are for Ujjain.
#'
#' The calculations include the changes suggested in items 15 and 16 of the
#' [errata](https://www.cs.tau.ac.il/~nachum/calendar-book/fourth-edition/errors.pdf)
#' for the 4th edition of *Calendrical Calculations*.
#'
#' @inheritParams hindu_solar_date
#' @return A vector object of astronomical Hindu dates.
#' @seealso [hindu_solar_date], [cal_astro_hindu_solar], [cal_astro_hindu_lunar]
#' @examples
#' tibble::tibble(
#'   gregorian = gregorian_date(2025, 4, 10:20),
#'   solar = as_astro_hindu_solar(gregorian),
#'   lunar = as_astro_hindu_lunar(gregorian)
#' )
#' @export
astro_hindu_solar_date <- function(
  year = integer(),
  month = integer(),
  day = integer()
) {
  new_date(
    year = year,
    month = month,
    day = day,
    calendar = cal_astro_hindu_solar
  )
}

#' @rdname astro_hindu_solar_date
#' @export
astro_hindu_lunar_date <- function(
  year = integer(),
  month = integer(),
  leap_month = logical(),
  day = integer(),
  leap_day = logical()
) {
  new_date(
    year = year,
    month = month,
    leap_month = leap_month,
    day = day,
    leap_day = leap_day,
    calendar = cal_astro_hindu_lunar
  )
}

#' @rdname astro_hindu_solar_date
#' @export
as_astro_hindu_solar <- function(date) {
  as_date(date, calendar = cal_astro_hindu_solar)
}

#' @rdname astro_hindu_solar_date
#' @export
as_astro_hindu_lunar <- function(date) {
  as_date(date, calendar = cal_astro_hindu_lunar)
}
