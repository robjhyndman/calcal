# ==============================================================================
# Mayan Calendars
# ==============================================================================

MAYAN_EPOCH <- -1137142 # fixed_from_jd(584283) # August 11, -3113

fixed_from_mayan_long_count <- function(count) {
  count <- as.data.frame(count) |> as.matrix()
  MAYAN_EPOCH + from_radix(count, c(20, 20, 18, 20))
}

mayan_long_count_from_fixed <- function(date) {
  date <- vec_data(date) - MAYAN_EPOCH
  out <- to_radix(date, c(20, 20, 18, 20))
  list(
    baktun = out[, 1],
    katun = out[, 2],
    tun = out[, 3],
    uinal = out[, 4],
    kin = out[, 5]
  )
}

validate_mayan_long_count <- function(date) {
  if (any(date$kin < 0 | date$kin > 19)) {
    stop("kin must be between 0 and 19")
  }
  if (any(date$uinal < 0 | date$uinal > 17)) {
    stop("uinal must be between 0 and 17")
  }
  if (any(date$tun < 0 | date$tun > 19)) {
    stop("tun must be between 0 and 19")
  }
  if (any(date$katun < 0 | date$katun > 19)) {
    stop("katun must be between 0 and 19")
  }
}

#' @rdname new_calendar
#' @format NULL
#' @export
cal_mayan <- new_calendar(
  "mayan",
  "May",
  c("baktun", "katun", "tun", "uinal", "kin"),
  validate_mayan_long_count,
  format_date,
  mayan_long_count_from_fixed,
  fixed_from_mayan_long_count
)

#' Mayan calendar dates
#'
#' There are three Mayan calendars: the famous "long count" calendar, the "Haab" calendar, and the "Tzolkin" calendar.
#' Only long count dates identify unique days. For the others, see [mayan_haab_date()].
#'
#' The Mayan long count calendar is a vigesimal (base-20) calendar with five components: kin (1 day), uinal (20 kin), tun (18 uinal), katun (20 tun), and baktun (20 katun). So each baktun is 20x18x20x20 = 144,000 days (approximately 394 years).
#'
#' @param baktun Numeric vector
#' @param katun Numeric vector
#' @param tun Numeric vector
#' @param uinal Numeric vector
#' @param kin Numeric vector
#' @seealso [cal_mayan], [mayan_haab_date]
#' @return A mayan vector object
#' @examples
#' gregorian_date(2012, 12, 10:30) |>
#'   as_mayan()
#' @export
mayan_date <- function(
  baktun = integer(),
  katun = integer(),
  tun = integer(),
  uinal = integer(),
  kin = integer()
) {
  new_date(
    baktun = baktun,
    katun = katun,
    tun = tun,
    uinal = uinal,
    kin = kin,
    calendar = cal_mayan
  )
}

#' @rdname mayan_date
#' @param date Vector of dates on some calendar
#' @export
as_mayan <- function(date) {
  as_date(date, calendar = cal_mayan)
}

# Haab, Tzolkin and calendar round ---------------------------------------------

MAYAN_HAAB_EPOCH <- MAYAN_EPOCH - 348 # Long count starts on 8 Cumku
MAYAN_TZOLKIN_EPOCH <- MAYAN_EPOCH - 159 # Long count starts on 4 Ahau

mayan_haab_ordinal <- function(date) {
  (date$month - 1) * 20 + date$day
}

mayan_haab_from_fixed <- function(date) {
  date <- vec_data(date)
  count <- (date - MAYAN_HAAB_EPOCH) %% 365
  out <- list(month = 1 + count %/% 20, day = count %% 20)
  # Keep original fixed data so we can invert
  attr(out, "fixed") <- date
  out
}

mayan_haab_on_or_before <- function(haab, date) {
  date - (date - mayan_haab_ordinal(haab) - MAYAN_HAAB_EPOCH) %% 365
}

mayan_tzolkin_ordinal <- function(date) {
  (date$number - 1 + 39 * (date$number - date$name)) %% 260
}

mayan_tzolkin_from_fixed <- function(date) {
  date <- vec_data(date)
  count <- date - MAYAN_TZOLKIN_EPOCH + 1
  out <- list(number = amod(count, 13), name = amod(count, 20))
  attr(out, "fixed") <- date
  out
}

mayan_tzolkin_on_or_before <- function(tzolkin, date) {
  date - (date - mayan_tzolkin_ordinal(tzolkin) - MAYAN_TZOLKIN_EPOCH) %% 260
}

mayan_round_from_fixed <- function(date) {
  out <- c(mayan_tzolkin_from_fixed(date), mayan_haab_from_fixed(date))
  attr(out, "fixed") <- vec_data(date)
  out
}

mayan_round_on_or_before <- function(round, date) {
  haab_count <- mayan_haab_ordinal(round) + MAYAN_HAAB_EPOCH
  diff <- mayan_tzolkin_ordinal(round) + MAYAN_TZOLKIN_EPOCH - haab_count
  date - (date - haab_count - 365 * diff) %% 18980
}

fixed_from_mayan_cycle <- function(date) {
  fixed <- attr(date, "fixed")
  if (is.null(fixed)) {
    stop(
      "Dates on this calendar repeat, so a reference date is needed. ",
      "Use the `on_or_before` argument of mayan_haab_date(), ",
      "mayan_tzolkin_date() or mayan_round_date()."
    )
  }
  fixed
}

validate_mayan_haab <- function(date) {
  if (any(date$month < 1 | date$month > 19)) {
    stop("month must be between 1 and 19")
  }
  if (any(date$day < 0 | date$day > 19)) {
    stop("day must be between 0 and 19")
  }
  if (any(date$month == 19 & date$day > 4)) {
    stop("day must be between 0 and 4 in month 19")
  }
}

validate_mayan_tzolkin <- function(date) {
  if (any(date$number < 1 | date$number > 13)) {
    stop("number must be between 1 and 13")
  }
  if (any(date$name < 1 | date$name > 20)) {
    stop("name must be between 1 and 20")
  }
}

validate_mayan_round <- function(date) {
  validate_mayan_tzolkin(date)
  validate_mayan_haab(date)
  # Only one in five combinations occurs. Any cycle can be used to check
  validate_exists(
    date,
    rep(TRUE, length(date$number)),
    mayan_round_from_fixed,
    function(date) mayan_round_on_or_before(date, 0)
  )
}

# Mayan dates are written with the day before the month
format_mayan_haab <- function(date) {
  parts <- base_granularities(date)
  month <- c(
    "Pop",
    "Uo",
    "Zip",
    "Zotz",
    "Tzec",
    "Xul",
    "Yaxkin",
    "Mol",
    "Chen",
    "Yax",
    "Zac",
    "Ceh",
    "Mac",
    "Kankin",
    "Muan",
    "Pax",
    "Kayab",
    "Cumku",
    "Uayeb"
  )[parts$month]
  sprintf("%.2d-%s", parts$day, month)
}

mayan_tzolkin_names <- c(
  "Imix",
  "Ik",
  "Akbal",
  "Kan",
  "Chicchan",
  "Cimi",
  "Manik",
  "Lamat",
  "Muluc",
  "Oc",
  "Chuen",
  "Eb",
  "Ben",
  "Ix",
  "Men",
  "Cib",
  "Caban",
  "Etznab",
  "Cauac",
  "Ahau"
)

format_mayan_tzolkin <- function(date) {
  parts <- base_granularities(date)
  sprintf("%.2d-%s", parts$number, mayan_tzolkin_names[parts$name])
}

format_mayan_round <- function(date) {
  paste(format_mayan_tzolkin(date), format_mayan_haab(date), sep = "-")
}

#' @rdname new_calendar
#' @format NULL
#' @export
cal_mayan_haab <- new_calendar(
  "mayan_haab",
  "MayH",
  c("month", "day"),
  validate_mayan_haab,
  format_mayan_haab,
  mayan_haab_from_fixed,
  fixed_from_mayan_cycle
)

#' @rdname new_calendar
#' @format NULL
#' @export
cal_mayan_tzolkin <- new_calendar(
  "mayan_tzolkin",
  "MayT",
  c("number", "name"),
  validate_mayan_tzolkin,
  format_mayan_tzolkin,
  mayan_tzolkin_from_fixed,
  fixed_from_mayan_cycle
)

#' @rdname new_calendar
#' @format NULL
#' @export
cal_mayan_round <- new_calendar(
  "mayan_round",
  "MayR",
  c("number", "name", "month", "day"),
  validate_mayan_round,
  format_mayan_round,
  mayan_round_from_fixed,
  fixed_from_mayan_cycle
)

#' Mayan Haab, Tzolkin and calendar round dates
#'
#' The Haab calendar has a cycle of 365 days, with 18 months of 20 days followed
#' by 5 extra days (Uayeb, specified as month 19). Days are numbered from 0.
#' The Tzolkin calendar has a cycle of 260 days, combining 13 numbers with
#' 20 names that change together each day. The calendar round combines the two,
#' and repeats every 18,980 days (approximately 52 years).
#' Only one in five combinations of Tzolkin and Haab dates occurs.
#'
#' The cycles are unnumbered, so these dates do not identify unique days.
#' Instead, `mayan_haab_date()`, `mayan_tzolkin_date()` and `mayan_round_date()`
#' return the latest matching day on or before a reference date.
#' No reference date is needed when converting from another calendar.
#'
#' @param month Numeric vector of Haab months (1 to 19)
#' @param day Numeric vector of Haab days (0 to 19)
#' @param on_or_before Reference dates on any calendar
#' @seealso [mayan_date], [cal_mayan_haab], [cal_mayan_tzolkin], [cal_mayan_round]
#' @return A vector object of Mayan dates
#' @examples
#' tibble::tibble(
#'   gregorian = gregorian_date(2012, 12, 19:23),
#'   haab = as_mayan_haab(gregorian),
#'   tzolkin = as_mayan_tzolkin(gregorian),
#'   round = as_mayan_round(gregorian)
#' )
#' # Start of the last two Haab years before 2026
#' mayan_haab_date(1, 0, on_or_before = c("2024-12-31", "2025-12-31")) |>
#'   as_gregorian()
#' @export
mayan_haab_date <- function(
  month = integer(),
  day = integer(),
  on_or_before
) {
  new_mayan_date(
    list(month = month, day = day),
    cal_mayan_haab,
    mayan_haab_on_or_before,
    on_or_before
  )
}

#' @rdname mayan_haab_date
#' @param number Numeric vector of Tzolkin numbers (1 to 13)
#' @param name Numeric vector of Tzolkin names (1 = Imix, ..., 20 = Ahau)
#' @export
mayan_tzolkin_date <- function(
  number = integer(),
  name = integer(),
  on_or_before
) {
  new_mayan_date(
    list(number = number, name = name),
    cal_mayan_tzolkin,
    mayan_tzolkin_on_or_before,
    on_or_before
  )
}

#' @rdname mayan_haab_date
#' @export
mayan_round_date <- function(
  number = integer(),
  name = integer(),
  month = integer(),
  day = integer(),
  on_or_before
) {
  new_mayan_date(
    list(number = number, name = name, month = month, day = day),
    cal_mayan_round,
    mayan_round_on_or_before,
    on_or_before
  )
}

new_mayan_date <- function(date, calendar, find_rd, on_or_before) {
  if (all(lengths(date) == 0L)) {
    return(as_date(date, calendar))
  }
  new_cyclic_date(date, calendar, find_rd, on_or_before)
}

#' @rdname mayan_haab_date
#' @param date Vector of dates on some calendar
#' @export
as_mayan_haab <- function(date) {
  as_date(date, calendar = cal_mayan_haab)
}

#' @rdname mayan_haab_date
#' @export
as_mayan_tzolkin <- function(date) {
  as_date(date, calendar = cal_mayan_tzolkin)
}

#' @rdname mayan_haab_date
#' @export
as_mayan_round <- function(date) {
  as_date(date, calendar = cal_mayan_round)
}

#' Mayan year bearers
#'
#' The year bearer is the Tzolkin name of the first day of the Haab year
#' containing each date. It is always one of Ik, Manik, Eb and Caban.
#'
#' @param date Vector of dates on some calendar
#' @return A character vector of Tzolkin names, with missing values for dates
#' in the 5 days at the end of the Haab year (Uayeb).
#' @seealso [mayan_haab_date]
#' @examples
#' mayan_year_bearer(gregorian_date(2020:2026, 7, 1))
#' @export
mayan_year_bearer <- function(date) {
  date <- vec_data(as_gregorian(date))
  start <- mayan_haab_on_or_before(list(month = 1, day = 0), date)
  out <- mayan_tzolkin_names[mayan_tzolkin_from_fixed(start)$name]
  out[date - start >= 360] <- NA
  out
}
