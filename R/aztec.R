# ==============================================================================
# Aztec Calendars
# ==============================================================================

# Using Caso's correlation: 13 August 1521 (Julian) was 2 Xocotlhuetzi, 1 Coatl
AZTEC_CORRELATION <- 555403 # vec_data(julian_date(1521, AUGUST, 13))
AZTEC_XIHUITL_CORRELATION <- AZTEC_CORRELATION - 201
AZTEC_TONALPOHUALLI_CORRELATION <- AZTEC_CORRELATION - 104

aztec_xihuitl_ordinal <- function(date) {
  (date$month - 1) * 20 + date$day - 1
}

aztec_xihuitl_from_fixed <- function(date) {
  date <- vec_data(date)
  count <- (date - AZTEC_XIHUITL_CORRELATION) %% 365
  out <- list(month = 1 + count %/% 20, day = 1 + count %% 20)
  # Keep original fixed data so we can invert
  attr(out, "fixed") <- date
  out
}

aztec_xihuitl_on_or_before <- function(xihuitl, date) {
  count <- aztec_xihuitl_ordinal(xihuitl) + AZTEC_XIHUITL_CORRELATION
  date - (date - count) %% 365
}

aztec_tonalpohualli_ordinal <- function(date) {
  (date$number - 1 + 39 * (date$number - date$name)) %% 260
}

aztec_tonalpohualli_from_fixed <- function(date) {
  date <- vec_data(date)
  count <- date - AZTEC_TONALPOHUALLI_CORRELATION + 1
  out <- list(number = amod(count, 13), name = amod(count, 20))
  attr(out, "fixed") <- date
  out
}

aztec_tonalpohualli_on_or_before <- function(tonalpohualli, date) {
  count <- aztec_tonalpohualli_ordinal(tonalpohualli) +
    AZTEC_TONALPOHUALLI_CORRELATION
  date - (date - count) %% 260
}

aztec_round_from_fixed <- function(date) {
  out <- c(aztec_tonalpohualli_from_fixed(date), aztec_xihuitl_from_fixed(date))
  attr(out, "fixed") <- vec_data(date)
  out
}

aztec_round_on_or_before <- function(round, date) {
  round_on_or_before(
    aztec_xihuitl_ordinal(round) + AZTEC_XIHUITL_CORRELATION,
    aztec_tonalpohualli_ordinal(round) + AZTEC_TONALPOHUALLI_CORRELATION,
    date
  )
}

validate_aztec_xihuitl <- function(date) {
  if (any(date$month < 1 | date$month > 19)) {
    stop("month must be between 1 and 19")
  }
  if (any(date$day < 1 | date$day > 20)) {
    stop("day must be between 1 and 20")
  }
  if (any(date$month == 19 & date$day > 5)) {
    stop("day must be between 1 and 5 in month 19")
  }
}

validate_aztec_tonalpohualli <- function(date) {
  if (any(date$number < 1 | date$number > 13)) {
    stop("number must be between 1 and 13")
  }
  if (any(date$name < 1 | date$name > 20)) {
    stop("name must be between 1 and 20")
  }
}

validate_aztec_round <- function(date) {
  validate_aztec_tonalpohualli(date)
  validate_aztec_xihuitl(date)
  # Only one in five combinations occurs. Any cycle can be used to check
  validate_exists(
    date,
    rep(TRUE, length(date$number)),
    aztec_round_from_fixed,
    function(date) aztec_round_on_or_before(date, 0)
  )
}

# Shown with the day before the month, as for Mayan dates
format_aztec_xihuitl <- function(date) {
  parts <- base_granularities(date)
  month <- c(
    "Izcalli",
    "Atlcahualo",
    "Tlacaxipehualiztli",
    "Tozoztontli",
    "Huei Tozoztli",
    "Toxcatl",
    "Etzalcualiztli",
    "Tecuilhuitontli",
    "Huei Tecuilhuitl",
    "Tlaxochimaco",
    "Xocotlhuetzi",
    "Ochpaniztli",
    "Teotleco",
    "Tepeilhuitl",
    "Quecholli",
    "Panquetzaliztli",
    "Atemoztli",
    "Tititl",
    "Nemontemi"
  )[parts$month]
  sprintf("%.2d-%s", parts$day, month)
}

aztec_tonalpohualli_names <- c(
  "Cipactli",
  "Ehecatl",
  "Calli",
  "Cuetzpallin",
  "Coatl",
  "Miquiztli",
  "Mazatl",
  "Tochtli",
  "Atl",
  "Itzcuintli",
  "Ozomatli",
  "Malinalli",
  "Acatl",
  "Ocelotl",
  "Quauhtli",
  "Cozcaquauhtli",
  "Ollin",
  "Tecpatl",
  "Quiahuitl",
  "Xochitl"
)

format_aztec_tonalpohualli <- function(date) {
  parts <- base_granularities(date)
  sprintf("%.2d-%s", parts$number, aztec_tonalpohualli_names[parts$name])
}

format_aztec_round <- function(date) {
  paste(
    format_aztec_tonalpohualli(date),
    format_aztec_xihuitl(date),
    sep = "-"
  )
}

#' @rdname new_calendar
#' @format NULL
#' @export
cal_aztec_xihuitl <- new_calendar(
  "aztec_xihuitl",
  "AztX",
  c("month", "day"),
  validate_aztec_xihuitl,
  format_aztec_xihuitl,
  aztec_xihuitl_from_fixed,
  fixed_from_cycle
)

#' @rdname new_calendar
#' @format NULL
#' @export
cal_aztec_tonalpohualli <- new_calendar(
  "aztec_tonalpohualli",
  "AztT",
  c("number", "name"),
  validate_aztec_tonalpohualli,
  format_aztec_tonalpohualli,
  aztec_tonalpohualli_from_fixed,
  fixed_from_cycle
)

#' @rdname new_calendar
#' @format NULL
#' @export
cal_aztec_round <- new_calendar(
  "aztec_round",
  "AztR",
  c("number", "name", "month", "day"),
  validate_aztec_round,
  format_aztec_round,
  aztec_round_from_fixed,
  fixed_from_cycle
)

#' Aztec calendar dates
#'
#' The Xihuitl calendar has a cycle of 365 days, with 18 months of 20 days
#' followed by 5 extra days (Nemontemi, specified as month 19).
#' The Tonalpohualli calendar has a cycle of 260 days, combining 13 numbers with
#' 20 names that change together each day. The calendar round combines the two,
#' and repeats every 18,980 days (approximately 52 years).
#' Only one in five combinations of Tonalpohualli and Xihuitl dates occurs.
#' Dates are based on Caso's correlation with the Julian calendar.
#'
#' The cycles are unnumbered, so these dates do not identify unique days.
#' Instead, `aztec_xihuitl_date()`, `aztec_tonalpohualli_date()` and
#' `aztec_round_date()` return the latest matching day on or before a reference
#' date. No reference date is needed when converting from another calendar.
#'
#' @param month Numeric vector of Xihuitl months (1 to 19)
#' @param day Numeric vector of Xihuitl days (1 to 20)
#' @param on_or_before Reference dates on any calendar
#' @seealso [aztec_xiuhmolpilli], [mayan_haab_date], [cal_aztec_xihuitl],
#' [cal_aztec_tonalpohualli], [cal_aztec_round]
#' @return A vector object of Aztec dates
#' @examples
#' # Fall of Tenochtitlan
#' tibble::tibble(
#'   julian = julian_date(1521, 8, 13),
#'   xihuitl = as_aztec_xihuitl(julian),
#'   tonalpohualli = as_aztec_tonalpohualli(julian),
#'   round = as_aztec_round(julian)
#' )
#' aztec_tonalpohualli_date(1, 5, on_or_before = "2025-12-31") |>
#'   as_gregorian()
#' @export
aztec_xihuitl_date <- function(
  month = integer(),
  day = integer(),
  on_or_before
) {
  new_cyclic_date(
    list(month = month, day = day),
    cal_aztec_xihuitl,
    aztec_xihuitl_on_or_before,
    on_or_before
  )
}

#' @rdname aztec_xihuitl_date
#' @param number Numeric vector of Tonalpohualli numbers (1 to 13)
#' @param name Numeric vector of Tonalpohualli names
#' (1 = Cipactli, ..., 20 = Xochitl)
#' @export
aztec_tonalpohualli_date <- function(
  number = integer(),
  name = integer(),
  on_or_before
) {
  new_cyclic_date(
    list(number = number, name = name),
    cal_aztec_tonalpohualli,
    aztec_tonalpohualli_on_or_before,
    on_or_before
  )
}

#' @rdname aztec_xihuitl_date
#' @export
aztec_round_date <- function(
  number = integer(),
  name = integer(),
  month = integer(),
  day = integer(),
  on_or_before
) {
  new_cyclic_date(
    list(number = number, name = name, month = month, day = day),
    cal_aztec_round,
    aztec_round_on_or_before,
    on_or_before
  )
}

#' @rdname aztec_xihuitl_date
#' @param date Vector of dates on some calendar
#' @export
as_aztec_xihuitl <- function(date) {
  as_date(date, calendar = cal_aztec_xihuitl)
}

#' @rdname aztec_xihuitl_date
#' @export
as_aztec_tonalpohualli <- function(date) {
  as_date(date, calendar = cal_aztec_tonalpohualli)
}

#' @rdname aztec_xihuitl_date
#' @export
as_aztec_round <- function(date) {
  as_date(date, calendar = cal_aztec_round)
}

#' Aztec year names
#'
#' Years in the 52-year Aztec cycle (Xiuhmolpilli) are named using the
#' Tonalpohualli date of the last day of the 18th month of the Xihuitl year.
#' The name is always one of Calli, Tochtli, Acatl and Tecpatl.
#'
#' @param date Vector of dates on some calendar
#' @return A character vector of year names, with missing values for dates in
#' the 5 days at the end of the Xihuitl year (Nemontemi).
#' @seealso [aztec_xihuitl_date]
#' @examples
#' aztec_xiuhmolpilli(julian_date(1519:1521, 8, 13))
#' @export
aztec_xiuhmolpilli <- function(date) {
  date <- vec_data(as_gregorian(date))
  last <- aztec_xihuitl_on_or_before(list(month = 18, day = 20), date + 364)
  parts <- aztec_tonalpohualli_from_fixed(last)
  out <- paste(parts$number, aztec_tonalpohualli_names[parts$name], sep = "-")
  out[is.na(date) | aztec_xihuitl_from_fixed(date)$month == 19] <- NA
  out
}
