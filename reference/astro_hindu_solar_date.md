# Astronomical Hindu solar and lunar calendar dates

These are versions of the Hindu solar and lunar calendars based on
modern astronomical calculations of the positions of the sun and moon,
rather than the traditional methods used by
[`hindu_solar_date()`](https://pkg.robjhyndman.com/calcal/reference/hindu_solar_date.md)
and
[`hindu_lunar_date()`](https://pkg.robjhyndman.com/calcal/reference/hindu_solar_date.md).
The solar calendar follows the Tamil rule, where a month begins on the
day that the sun enters a sign of the zodiac before sunset. The lunar
calendar uses months that begin at the new moon. Years are numbered
using the Saka era for the solar calendar, and the Vikrama era for the
lunar calendar. All calculations are for Ujjain.

## Usage

``` r
astro_hindu_solar_date(year = integer(), month = integer(), day = integer())

astro_hindu_lunar_date(
  year = integer(),
  month = integer(),
  leap_month = logical(),
  day = integer(),
  leap_day = logical()
)

as_astro_hindu_solar(date)

as_astro_hindu_lunar(date)
```

## Arguments

- year:

  A numeric vector of years

- month:

  A numeric vector of months

- day:

  A numeric vector of days

- leap_month:

  A logical vector indicating if month is a leap month

- leap_day:

  A logical vector indicating if day is a leap day

- date:

  A date vector on some calendar

## Value

A vector object of astronomical Hindu dates.

## Details

The calculations include the changes suggested in items 15 and 16 of the
[errata](https://www.cs.tau.ac.il/~nachum/calendar-book/fourth-edition/errors.pdf)
for the 4th edition of *Calendrical Calculations*.

## See also

[hindu_solar_date](https://pkg.robjhyndman.com/calcal/reference/hindu_solar_date.md),
[cal_astro_hindu_solar](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md),
[cal_astro_hindu_lunar](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md)

## Examples

``` r
tibble::tibble(
  gregorian = gregorian_date(2025, 4, 10:20),
  solar = as_astro_hindu_solar(gregorian),
  lunar = as_astro_hindu_lunar(gregorian)
)
#> # A tibble: 11 × 3
#>      gregorian        solar         lunar
#>          <Gre>      <AHinS>       <AHinL>
#>  1 2025-Apr-10 1946-Mina-27  2082-Cait-13
#>  2 2025-Apr-11 1946-Mina-28  2082-Cait-14
#>  3 2025-Apr-12 1946-Mina-29  2082-Cait-15
#>  4 2025-Apr-13 1946-Mina-30  2082-Cait-16
#>  5 2025-Apr-14 1947-Mesa-01 2082-Cait-16*
#>  6 2025-Apr-15 1947-Mesa-02  2082-Cait-17
#>  7 2025-Apr-16 1947-Mesa-03  2082-Cait-18
#>  8 2025-Apr-17 1947-Mesa-04  2082-Cait-19
#>  9 2025-Apr-18 1947-Mesa-05  2082-Cait-20
#> 10 2025-Apr-19 1947-Mesa-06  2082-Cait-21
#> 11 2025-Apr-20 1947-Mesa-07  2082-Cait-22
```
