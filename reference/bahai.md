# Bahá'í calendar dates

The Bahá'í calendar is a solar calendar used in the Bahá'í faith
comprising 18 months, with four or five intercalary days each year
(Ayyám-i-Há, specified as month 20). There are two versions.

## Usage

``` r
bahai_date(
  major = integer(),
  cycle = integer(),
  year = integer(),
  month = integer(),
  day = integer()
)

as_bahai(date)

astro_bahai_date(
  major = integer(),
  cycle = integer(),
  year = integer(),
  month = integer(),
  day = integer()
)

as_astro_bahai(date)
```

## Arguments

- major:

  A numeric vector of major periods

- cycle:

  A numeric vector of cycles

- year:

  A numeric vector of years within the cycles

- month:

  A numeric vector of months

- day:

  A numeric vector of days

- date:

  A numeric vector of dates

## Value

A bahai vector object

## Details

- `bahai_date()` and `as_bahai()` use the arithmetic version, followed
  in Western countries before 2015, in which each year starts on 21
  March on the Gregorian calendar.

- `astro_bahai_date()` and `as_astro_bahai()` use the astronomical
  version, followed by all Bahá'ís since 21 March 2015. Each year starts
  on the day (from sunset to sunset) containing the northern Spring
  equinox in Tehran.

## Accuracy

In 2026, the equinox was within a minute of sunset in Tehran. The
official new year was 21 March, but the calculation gives 20 March, so
astronomical dates from 1 March 2026 to 1 March 2027 are a day ahead of
the official calendar.

## See also

[cal_bahai](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md),
[cal_astro_bahai](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md),
[bahai_new_year](https://pkg.robjhyndman.com/calcal/reference/bahai_new_year.md)

## Examples

``` r
tibble::tibble(
  gregorian = gregorian_date(2025, 2, 15) + 0:30,
  bahai = as_bahai(gregorian),
  astro_bahai = as_astro_bahai(gregorian)
)
#> # A tibble: 31 × 3
#>      gregorian            bahai      astro_bahai
#>          <Gre>            <Bah>           <ABah>
#>  1 2025-Feb-15 01-10-10-Mulk-09 01-10-10-Mulk-10
#>  2 2025-Feb-16 01-10-10-Mulk-10 01-10-10-Mulk-11
#>  3 2025-Feb-17 01-10-10-Mulk-11 01-10-10-Mulk-12
#>  4 2025-Feb-18 01-10-10-Mulk-12 01-10-10-Mulk-13
#>  5 2025-Feb-19 01-10-10-Mulk-13 01-10-10-Mulk-14
#>  6 2025-Feb-20 01-10-10-Mulk-14 01-10-10-Mulk-15
#>  7 2025-Feb-21 01-10-10-Mulk-15 01-10-10-Mulk-16
#>  8 2025-Feb-22 01-10-10-Mulk-16 01-10-10-Mulk-17
#>  9 2025-Feb-23 01-10-10-Mulk-17 01-10-10-Mulk-18
#> 10 2025-Feb-24 01-10-10-Mulk-18 01-10-10-Mulk-19
#> # ℹ 21 more rows
bahai_date(1, 10, 11, 3, 5:7)
#> <bahai[3]>
#> [1] 01-10-11-Jamal-05 01-10-11-Jamal-06 01-10-11-Jamal-07
```
