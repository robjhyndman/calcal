.calendar_registry <- new.env(parent = emptyenv())

#' Define calendar objects
#'
#' Generate a calendar object of class "calendar". Examples of calendars
#' produced in this way include `cal_chinese`, `cal_gregorian`, `cal_hebrew`, `cal_islamic`,
#' and `cal_iso`.
#'
#' @param name Name of calendar
#' @param short_name Short name of calendar
#' @param granularities Character vector with names of granularities of calendar
#' (e.g., for the Gregorian calendar, the granularities are `year`, `month`, and `day`).
#' @param validate_granularities Function to check granularities are valid (e.g.,
#' Gregorian months should be between 1 and 12).
#' @param format Function to specify date format as a character string.
#' @param from_rd Function to convert from RD to calendar date.
#' @param to_rd Function to convert from calendar date to RD.
#' @return A calendar object of class "calendar"
#' @examples
#' cal_gregorian
#' tibble::tibble(
#'   x = new_date(year = 2025, month = 5, day = 1:31, calendar = cal_gregorian),
#'   y = as_date(x, calendar = cal_islamic)
#' )
#' @export
new_calendar <- function(
  name,
  short_name,
  granularities,
  validate_granularities,
  format,
  from_rd,
  to_rd
) {
  out <- structure(
    list(
      name = name,
      short_name = short_name,
      granularities = granularities,
      validate_granularities = validate_granularities,
      format = format,
      from_rd = from_rd,
      to_rd = to_rd
    ),
    class = "calendar"
  )
  .calendar_registry[[name]] <- out
  out
}

# Return calendar given a date vector.
# Class structure of date vector is c("rdvec", <calendar_name>, "vctrs_vctr")
get_calendar <- function(date) {
  classes <- class(date)
  calendar_name <- classes[classes != "rdvec" & classes != "vctrs_vctr"]
  .calendar_registry[[calendar_name]]
}

#' @export
print.calendar <- function(x, ...) {
  cat(
    "Calendar: ",
    x$name,
    "\n",
    "Granularities: ",
    paste(granularity_names(x), collapse = ", "),
    "\n",
    sep = ""
  )
}

#' Create a new date vector or convert a date vector to a new calendar
#'
#' New dates can be calculated using `new_date()` for any calendar. Dates can be
#' converted from one calendar to another using `as_date()`. `as_date()` also works
#' with the native R `Date` class, character strings that can be converted by
#' [as.Date()], and lists of granularities. When applied to
#' numbers, the conversion is from the RD day number (with day 1 being
#' 01-01-01 on the Gregorian calendar).
#'
#' @param date Date vector on some calendar
#' @param calendar Target calendar of class "calendar"
#' @param ... Named arguments denoting the granularities required for `calendar`.
#' @return A date vector of class "rdvec" with the specified calendar.
#' @examples
#' april2025 <- new_date(year = 2025, month = 4, day = 1:30, calendar = cal_gregorian)
#' as_date(april2025, calendar = cal_iso)
#' @rdname new_date
#' @export
as_date <- function(date, calendar) {
  UseMethod("as_date")
}

#' @export
as_date.numeric <- function(date, calendar) {
  new_rdvec(floor(date), calendar)
}

#' @export
as_date.Date <- function(date, calendar) {
  new_rdvec(
    floor(as.numeric(date)) + as.numeric(gregorian_date(1970, 1, 1)),
    calendar
  )
}

#' @export
as_date.list <- function(date, calendar) {
  gnames <- granularity_names(calendar)
  # Set up empty granularities with correct names
  if (length(date) == 0L) {
    date <- lapply(gnames, function(x) vector("integer"))
    names(date) <- gnames
  }
  # Check arguments are valid granularities
  if (any(!(names(date) %in% gnames))) {
    invalid_grans <- names(date)[!(names(date) %in% gnames)]
    stop(paste("Invalid granularities:", paste(invalid_grans, collapse = ", ")))
  }
  # Convert to integers
  lst <- lapply(date, vec_cast, to = integer())
  # Common length recycling
  if (length(lst[[gnames[1]]]) == 0L) {
    # No years gives no dates
    lst <- vec_recycle_common(!!!lst)
  } else {
    # Other empty arguments have been omitted, so give an error
    lst <- lapply(lst, vec_recycle, size = max(lengths(lst)))
  }
  # Check the granularities are valid
  lst_nomissing <- stats::na.omit(as.data.frame(lst)) |> as.list()
  names(lst_nomissing) <- names(lst)
  calendar$validate_granularities(lst_nomissing)
  # Convert to RD
  if (all(unlist(lapply(lst, length)) == 0L)) {
    rd <- integer()
  } else if (length(lst_nomissing[[1]]) == 0L) {
    rd <- rep(NA_real_, length(lst[[1]]))
  } else {
    rd <- calendar$to_rd(lst)
  }
  # Create the new date object
  new_rdvec(rd, calendar)
}

#' @export
as_date.rdvec <- function(date, calendar) {
  new_rdvec(floor(vec_data(date)), calendar)
}

#' @export
as_date.character <- function(date, calendar) {
  as_date(as.Date(date), calendar)
}

#' @export
as_date.default <- function(date, calendar) {
  stop("Cannot convert to date")
}

# Check that dates exist, by converting them to RD and back.
# This can be slow, so is only done for the elements where check is TRUE
validate_exists <- function(date, check, from_rd, to_rd) {
  if (any(check)) {
    date <- lapply(date, function(x) x[check])
    if (any(unlist(Map(`!=`, from_rd(to_rd(date))[names(date)], date)))) {
      stop("date does not exist in this calendar")
    }
  }
}

base_granularities <- function(date) {
  calendar <- get_calendar(date)
  if (all(is.na(date))) {
    # Many conversions need at least one date
    gran <- granularity_names(calendar)
    out <- lapply(gran, function(x) {
      rep(if (grepl("^leap", x)) NA else NA_integer_, length(date))
    })
    return(stats::setNames(out, gran))
  }
  calendar$from_rd(vec_data(date))
}

#' @export
as.list.rdvec <- function(x, ...) {
  base_granularities(x)
}

#' @export
as.data.frame.rdvec <- function(x, ...) {
  as.data.frame(base_granularities(x))
}

#' @export
as.Date.rdvec <- function(x, ...) {
  # RD 719163 is 1970-01-01
  as.Date(vec_data(x) - 719163, origin = "1970-01-01")
}

#' @rdname new_date
#' @export
new_date <- function(..., calendar) {
  as_date(list(...), calendar)
}

# Dates on calendars that repeat don't identify a unique day.
# Find the latest day on or before a reference date, using find_rd(date, rd)
new_cyclic_date <- function(date, calendar, find_rd, on_or_before) {
  if (all(lengths(date) == 0L)) {
    return(as_date(date, calendar))
  }
  on_or_before <- vec_data(as_gregorian(on_or_before))
  args <- vec_recycle_common(!!!date, on_or_before = on_or_before)
  calendar$to_rd <- function(date) find_rd(date, args$on_or_before)
  as_date(args[names(date)], calendar)
}

# These calendars keep the original RD as an attribute so they can be inverted
fixed_from_cycle <- function(date) {
  fixed <- attr(date, "fixed")
  if (is.null(fixed)) {
    stop(
      "Dates on this calendar repeat, so a reference date is needed. ",
      "Use the `on_or_before` argument of the function for creating dates."
    )
  }
  fixed
}

# Latest day on or before date, at given positions in the 365 day and 260 day
# cycles used in the Mayan and Aztec calendars
round_on_or_before <- function(count365, count260, date) {
  date - (date - count365 - 365 * (count260 - count365)) %% 18980
}

new_rdvec <- function(rd = integer(), calendar = cal_gregorian) {
  out <- new_vctr(vec_cast(rd, double()), class = "rdvec")
  class(out) <- c("rdvec", calendar$name, "vctrs_vctr")
  out
}

#' @export
format.rdvec <- function(x, ...) {
  get_calendar(x)$format(x)
}

# Generic date format function. Months can take names
# Everything else is shown as an integer
# Leap years/months shown via asterisks
format_date <- function(date, month_name = NULL) {
  parts <- base_granularities(date)
  if ("month" %in% names(parts)) {
    if (!is.null(month_name)) {
      parts[["month"]] <- month_name[parts[["month"]]]
    } else {
      parts[["month"]] <- sprintf("%.2d", parts[["month"]])
    }
  }
  if ("leap_year" %in% names(parts)) {
    parts[["year"]] <- as.character(parts[["year"]])
    leap <- which(as.logical(parts[["leap_year"]]))
    parts[["year"]][leap] <- paste0(parts[["year"]][leap], "*")
  }
  if ("leap_month" %in% names(parts)) {
    leap <- which(as.logical(parts[["leap_month"]]))
    parts[["month"]][leap] <- paste0(parts[["month"]][leap], "*")
  }
  if ("leap_day" %in% names(parts)) {
    parts[["day"]] <- as.character(parts[["day"]])
    leap <- which(as.logical(parts[["leap_day"]]))
    parts[["day"]][leap] <- paste0(parts[["day"]][leap], "*")
  }
  # Drop leap year and leap Month
  parts <- parts[!(names(parts) %in% c("leap_year", "leap_month", "leap_day"))]
  for (i in seq_along(parts)) {
    if (is.numeric(parts[[i]])) {
      parts[[i]] <- sprintf("%.2d", parts[[i]])
    }
  }
  apply(as.data.frame(parts), 1, function(x) {
    paste(x, collapse = "-")
  })
}

#' @export
vec_cast.rdvec.rdvec <- function(x, to, ...) x
#' @export
vec_cast.double.rdvec <- function(x, to, ...) vec_data(x)
#' @export
vec_cast.integer.rdvec <- function(x, to, ...) as.integer(vec_data(x))
#' @export
vec_cast.rdvec.double <- function(x, to, ...) new_rdvec(x)
#' @export
vec_cast.rdvec.integer <- function(x, to, ...) new_rdvec(x)

#' @export
vec_ptype2.rdvec.rdvec <- function(x, y, ...) {
  ## Check same calendar
  if (!identical(get_calendar(x), get_calendar(y))) {
    stop("Not a common calendar")
  }
  new_rdvec(calendar = get_calendar(x))
}

#' @export
vec_ptype2.rdvec.double <- function(x, y, ...) {
  new_rdvec(calendar = get_calendar(x))
}

#' @export
vec_ptype2.double.rdvec <- function(x, y, ...) {
  new_rdvec(calendar = get_calendar(y))
}

#' @export
vec_ptype2.rdvec.integer <- function(x, y, ...) {
  new_rdvec(calendar = get_calendar(x))
}

#' @export
vec_ptype2.integer.rdvec <- function(x, y, ...) {
  new_rdvec(calendar = get_calendar(y))
}

#' @export
vec_ptype_abbr.rdvec <- function(x, ...) {
  get_calendar(x)$short_name
}

#' @export
obj_print_header.rdvec <- function(x, ...) {
  class(x) <- c(get_calendar(x)$name, class(x))
  NextMethod()
}
