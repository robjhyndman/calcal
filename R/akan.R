# ==============================================================================
# Akan Calendar
# ==============================================================================

AKAN_EPOCH <- 37 # Day 0 of the cycle

akan_from_fixed <- function(date) {
  date <- vec_data(date)
  out <- list(
    prefix = amod(date - AKAN_EPOCH, 6),
    stem = amod(date - AKAN_EPOCH, 7)
  )
  # Keep original fixed data so we can invert
  attr(out, "fixed") <- date
  out
}

akan_on_or_before <- function(akan, date) {
  count <- akan$prefix + 36 * (akan$stem - akan$prefix)
  date - (date - AKAN_EPOCH - count) %% 42
}

validate_akan <- function(date) {
  if (any(date$prefix < 1 | date$prefix > 6)) {
    stop("prefix must be between 1 and 6")
  }
  if (any(date$stem < 1 | date$stem > 7)) {
    stop("stem must be between 1 and 7")
  }
}

format_akan <- function(date) {
  parts <- base_granularities(date)
  prefix <- c("Nwona", "Nkyi", "Kuru", "Kwa", "Mono", "Fo")
  stem <- c("Wukuo", "Yaw", "Fie", "Memene", "Kwasi", "Dwo", "Bene")
  paste(prefix[parts$prefix], stem[parts$stem], sep = "-")
}

#' @rdname new_calendar
#' @format NULL
#' @export
cal_akan <- new_calendar(
  "akan",
  "Aka",
  c("prefix", "stem"),
  validate_akan,
  format_akan,
  akan_from_fixed,
  fixed_from_cycle
)

#' Akan calendar dates
#'
#' The Akan people of West Africa use a cycle of 42 days, combining 6 prefixes
#' with 7 stems that change together each day. The stems correspond to the days
#' of the week, starting on Wednesday.
#'
#' The cycles are unnumbered, so an Akan date does not identify a unique day.
#' Instead, `akan_date()` returns the latest matching day on or before a
#' reference date. No reference date is needed when converting from another
#' calendar.
#'
#' @param prefix Numeric vector of prefixes (1 = Nwona, 2 = Nkyi, 3 = Kuru,
#' 4 = Kwa, 5 = Mono, 6 = Fo)
#' @param stem Numeric vector of stems (1 = Wukuo, 2 = Yaw, 3 = Fie, 4 = Memene,
#' 5 = Kwasi, 6 = Dwo, 7 = Bene)
#' @param on_or_before Reference dates on any calendar
#' @return An akan vector object
#' @seealso [cal_akan]
#' @examples
#' gregorian_date(2025, 6, 1:10) |>
#'   as_akan()
#' akan_date(3, 5, on_or_before = "2025-12-31") |>
#'   as_gregorian()
#' @export
akan_date <- function(prefix = integer(), stem = integer(), on_or_before) {
  new_cyclic_date(
    list(prefix = prefix, stem = stem),
    cal_akan,
    akan_on_or_before,
    on_or_before
  )
}

#' @rdname akan_date
#' @param date Vector of dates on some calendar
#' @export
as_akan <- function(date) {
  as_date(date, calendar = cal_akan)
}
