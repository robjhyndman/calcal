# Aztec calendar dates

The Xihuitl calendar has a cycle of 365 days, with 18 months of 20 days
followed by 5 extra days (Nemontemi, specified as month 19). The
Tonalpohualli calendar has a cycle of 260 days, combining 13 numbers
with 20 names that change together each day. The calendar round combines
the two, and repeats every 18,980 days (approximately 52 years). Only
one in five combinations of Tonalpohualli and Xihuitl dates occurs.
Dates are based on Caso's correlation with the Julian calendar.

## Usage

``` r
aztec_xihuitl_date(month = integer(), day = integer(), on_or_before)

aztec_tonalpohualli_date(number = integer(), name = integer(), on_or_before)

aztec_round_date(
  number = integer(),
  name = integer(),
  month = integer(),
  day = integer(),
  on_or_before
)

as_aztec_xihuitl(date)

as_aztec_tonalpohualli(date)

as_aztec_round(date)
```

## Arguments

- month:

  Numeric vector of Xihuitl months (1 to 19)

- day:

  Numeric vector of Xihuitl days (1 to 20)

- on_or_before:

  Reference dates on any calendar

- number:

  Numeric vector of Tonalpohualli numbers (1 to 13)

- name:

  Numeric vector of Tonalpohualli names (1 = Cipactli, ..., 20 =
  Xochitl)

- date:

  Vector of dates on some calendar

## Value

A vector object of Aztec dates

## Details

The cycles are unnumbered, so these dates do not identify unique days.
Instead, `aztec_xihuitl_date()`, `aztec_tonalpohualli_date()` and
`aztec_round_date()` return the latest matching day on or before a
reference date. No reference date is needed when converting from another
calendar.

## See also

[aztec_xiuhmolpilli](https://pkg.robjhyndman.com/calcal/reference/aztec_xiuhmolpilli.md),
[mayan_haab_date](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md),
[cal_aztec_xihuitl](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md),
[cal_aztec_tonalpohualli](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md),
[cal_aztec_round](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md)

## Examples

``` r
# Fall of Tenochtitlan
tibble::tibble(
  julian = julian_date(1521, 8, 13),
  xihuitl = as_aztec_xihuitl(julian),
  tonalpohualli = as_aztec_tonalpohualli(julian),
  round = as_aztec_round(julian)
)
#> # A tibble: 1 × 4
#>        julian         xihuitl tonalpohualli                    round
#>         <Jul>          <AztX>        <AztT>                   <AztR>
#> 1 1521-Aug-13 02-Xocotlhuetzi      01-Coatl 01-Coatl-02-Xocotlhuetzi
aztec_tonalpohualli_date(1, 5, on_or_before = "2025-12-31") |>
  as_gregorian()
#> <gregorian[1]>
#> [1] 2025-Aug-20
```
