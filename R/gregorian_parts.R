#' Compute granularities from dates
#'
#' Compute days, weeks, or months from a vector of dates. These work for Gregorian
#' dates, and for some other calendars where it makes sense. In particular, `day_of_week`
#' has been implemented for many calendars that contain the concept of a week. Similarly,
#' `day_of_month`, `day_of_year` and `days_remaining` will work for several calendars.
#' For `day_of_year` and `days_remaining`, the calendar must have a `year` granularity, and
#' the Roman calendar is not supported.
#'
#' @details
#' \code{week_of_year()} returns the ISO 8601 week number with \code{first_day} as Monday.
#' Under this standard, week 1 of a year is defined as the first week with at least 4 days in the year;
#' equivalently, it is the week  containing 4 January. There is no week 0; instead week 1 of a year may
#' begin in the previous calendar year.
#'
#' \code{week_of_month()} is defined analogously where week 1 of a month is the first week with at least
#' 4 days in the month; equivalently, it is the week containing the 4th day of the month. There is no week 0;
#' instead week 1 of a month may begin in the previous calendar month.
#'
#' These definitions of weeks are based on Gregorian years and months, so \code{week_of_year()} is only
#' available for Gregorian and ISO dates, and \code{week_of_month()} is only available for Gregorian dates.
#' Dates on other calendars can be converted using \code{\link{as_gregorian}()} first.
#'
#' \code{days_remaining()} returns the number of days remaining in the year.
#'
#' Other functions should be self-explanatory.
#'
#' @param date A vector of dates
#' @param first_day Character denoting first day of the week. Default is \code{"Monday"}
#' @param ... Other arguments used for specific calendars
#' @return A vector of numerical values for the requested granularity. In the case of `day_of_week()`, it returns a character vector of the name of the day of the week, or a numeric vector if `numeric = TRUE` is specified.
#' @examples
#' april2025 <- gregorian_date(2025, 4, 1:30)
#' day_of_week(april2025)
#' day_of_month(april2025)
#' day_of_year(april2025)
#' days_remaining(april2025)
#' week_of_month(april2025)
#' week_of_year(april2025)
#' month_of_year(april2025)
#' @rdname gregorian-parts
#' @export
day_of_week <- function(date, ...) {
  UseMethod("day_of_week")
}

#' @export
day_of_week.default <- function(date, ...) {
  day_of_week(as_gregorian(date), ...)
}

#' @export
day_of_week.gregorian <- function(
  date,
  numeric = FALSE,
  first_day = "Monday",
  abbreviate = FALSE,
  ...
) {
  dow <- day_of_week_from_fixed(date) + 1
  if (numeric) {
    first_day <- pmatch(
      first_day,
      c(
        "Sunday",
        "Monday",
        "Tuesday",
        "Wednesday",
        "Thursday",
        "Friday",
        "Saturday"
      )
    )
    if (is.na(first_day)) {
      stop("I can't determine the first day of the week")
    }
    return((dow - first_day) %% 7 + 1)
  } else {
    if (abbreviate) {
      return(c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[dow])
    } else {
      return(c(
        "Sunday",
        "Monday",
        "Tuesday",
        "Wednesday",
        "Thursday",
        "Friday",
        "Saturday"
      )[dow])
    }
  }
}

#' @rdname gregorian-parts
#' @export
day_of_month <- function(date) {
  if (!("month" %in% granularity_names(date))) {
    stop("Date must contain months")
  }
  granularity(date, "day")
}

#' @rdname gregorian-parts
#' @export
# Day number in year. Called day_number in CC book and code
# Rewritten to work for any calendar with a clear start to each year
day_of_year <- function(date) {
  days_to_year_limit(date, -1) + 1
}

#' @rdname gregorian-parts
#' @export
days_remaining <- function(date) {
  days_to_year_limit(date, 1)
}

# Number of days from date to the first (direction = -1) or last (direction = 1)
# day of the year containing it. Because years start in different ways (and may
# have leap months, etc.), this uses a binary search for the change of year.
days_to_year_limit <- function(date, direction) {
  calendar <- get_calendar(date)
  gran <- granularity_names(calendar)
  if (!("year" %in% gran)) {
    stop("Date must contain years")
  }
  if (calendar$name == "roman_date") {
    # Dates after the Ides of December are named using the following year
    stop("Not available for Roman dates. Convert using as_julian() first.")
  }
  if (length(date) == 0L) {
    return(numeric())
  }
  # Years may only be unique within cycles
  year_parts <- gran[seq_len(match("year", gran))]
  rd <- vec_data(date)
  year <- calendar$from_rd(rd)[year_parts]
  days <- rep(0, length(rd))
  # All years are shorter than 512 days
  for (step in 2^(8:0)) {
    try_year <- calendar$from_rd(rd + direction * (days + step))[year_parts]
    same_year <- Reduce(`&`, Map(`==`, try_year, year))
    days <- days + step * same_year
  }
  days
}

#' @rdname gregorian-parts
#' @export
week_of_month <- function(date, first_day = "Monday") {
  if (!inherits(date, "gregorian")) {
    stop(
      "Only available for Gregorian dates. Convert using as_gregorian() first."
    )
  }
  dow <- day_of_week(date, numeric = TRUE, first_day = first_day)
  date <- date + (4 - dow)
  day1 <- gregorian_date(
    granularity(date, "year"),
    granularity(date, "month"),
    1
  )
  (date - day1) %/% 7 + 1
}

#' @rdname gregorian-parts
#' @export
week_of_year <- function(date, first_day = "Monday") {
  if (!inherits(date, c("gregorian", "iso"))) {
    stop(
      "Only available for Gregorian and ISO dates. Convert using as_gregorian() first."
    )
  }
  date <- as_gregorian(date)
  dow <- day_of_week(date, numeric = TRUE, first_day = first_day)
  date <- date + (4 - dow)
  jan1 <- gregorian_date(granularity(date, "year"), JANUARY, 1)
  (date - jan1) %/% 7 + 1
}

#' @rdname gregorian-parts
#' @export
month_of_year <- function(date) {
  granularity(date, "month")
}

#' @rdname gregorian-parts
#' @export
year <- function(date) {
  granularity(date, "year")
}
