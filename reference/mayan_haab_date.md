# Mayan Haab, Tzolkin and calendar round dates

The Haab calendar has a cycle of 365 days, with 18 months of 20 days
followed by 5 extra days (Uayeb, specified as month 19). Days are
numbered from 0. The Tzolkin calendar has a cycle of 260 days, combining
13 numbers with 20 names that change together each day. The calendar
round combines the two, and repeats every 18,980 days (approximately 52
years). Only one in five combinations of Tzolkin and Haab dates occurs.

## Usage

``` r
mayan_haab_date(month = integer(), day = integer(), on_or_before)

mayan_tzolkin_date(number = integer(), name = integer(), on_or_before)

mayan_round_date(
  number = integer(),
  name = integer(),
  month = integer(),
  day = integer(),
  on_or_before
)

as_mayan_haab(date)

as_mayan_tzolkin(date)

as_mayan_round(date)
```

## Arguments

- month:

  Numeric vector of Haab months (1 to 19)

- day:

  Numeric vector of Haab days (0 to 19)

- on_or_before:

  Reference dates on any calendar

- number:

  Numeric vector of Tzolkin numbers (1 to 13)

- name:

  Numeric vector of Tzolkin names (1 = Imix, ..., 20 = Ahau)

- date:

  Vector of dates on some calendar

## Value

A vector object of Mayan dates

## Details

The cycles are unnumbered, so these dates do not identify unique days.
Instead, `mayan_haab_date()`, `mayan_tzolkin_date()` and
`mayan_round_date()` return the latest matching day on or before a
reference date. No reference date is needed when converting from another
calendar.

## See also

[mayan_date](https://pkg.robjhyndman.com/calcal/reference/mayan_date.md),
[cal_mayan_haab](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md),
[cal_mayan_tzolkin](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md),
[cal_mayan_round](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md)

## Examples

``` r
tibble::tibble(
  gregorian = gregorian_date(2012, 12, 19:23),
  haab = as_mayan_haab(gregorian),
  tzolkin = as_mayan_tzolkin(gregorian),
  round = as_mayan_round(gregorian)
)
#> # A tibble: 5 × 4
#>     gregorian      haab   tzolkin               round
#>         <Gre>    <MayH>    <MayT>              <MayR>
#> 1 2012-Dec-19 01-Kankin 02-Etznab 02-Etznab-01-Kankin
#> 2 2012-Dec-20 02-Kankin  03-Cauac  03-Cauac-02-Kankin
#> 3 2012-Dec-21 03-Kankin   04-Ahau   04-Ahau-03-Kankin
#> 4 2012-Dec-22 04-Kankin   05-Imix   05-Imix-04-Kankin
#> 5 2012-Dec-23 05-Kankin     06-Ik     06-Ik-05-Kankin
# Start of the last two Haab years before 2026
mayan_haab_date(1, 0, on_or_before = c("2024-12-31", "2025-12-31")) |>
  as_gregorian()
#> <gregorian[2]>
#> [1] 2024-Mar-30 2025-Mar-30
```
