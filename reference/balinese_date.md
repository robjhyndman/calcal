# Balinese Pawukon calendar dates

The Balinese calendar repeats every 210 days. It has 10 concurrent
weeks, of lengths 1, 2, ..., 10 days. The 210 day cycles are unnumbered,
so a Balinese date does not identify a unique day. Instead,
`balinese_date()` returns the latest matching day on or before a
reference date.

## Usage

``` r
balinese_date(
  luang = integer(),
  dwiwara = integer(),
  triwara = integer(),
  caturwara = integer(),
  pancawara = integer(),
  sadwara = integer(),
  saptawara = integer(),
  asatawara = integer(),
  sangawara = integer(),
  dasawara = integer(),
  on_or_before = NULL
)

as_balinese(date)
```

## Arguments

- luang:

  A numeric vector

- dwiwara:

  A numeric vector

- triwara:

  A numeric vector

- caturwara:

  A numeric vector

- pancawara:

  A numeric vector

- sadwara:

  A numeric vector

- saptawara:

  A numeric vector

- asatawara:

  A numeric vector

- sangawara:

  A numeric vector

- dasawara:

  A numeric vector

- on_or_before:

  Reference dates on any calendar. If `NULL`, the last occurrence in the
  current Gregorian year is used, with a warning.

- date:

  A vector of dates on some calendar.

## Value

A balinese vector object

## Details

Dates are printed in the customary way, giving the names of the day in
the 7-day week (saptawara), the day in the 5-day week (pancawara), and
the week within the 210-day cycle (wuku); for example,
Buda-Keliwon-Dunggulan. These three names identify each of the 210 days.

## See also

[kajeng_keliwon](https://pkg.robjhyndman.com/calcal/reference/kajeng_keliwon.md)

## Examples

``` r
gregorian_date(2025, 6, 1:10) |>
  as_balinese()
#> <balinese[10]>
#>  [1] Redite-Wage-Krulut       Soma-Keliwon-Krulut      Anggara-Umanis-Krulut   
#>  [4] Buda-Paing-Krulut        Wraspati-Pon-Krulut      Sukra-Wage-Krulut       
#>  [7] Saniscara-Keliwon-Krulut Redite-Umanis-Merakih    Soma-Paing-Merakih      
#> [10] Anggara-Pon-Merakih     
balinese_date(0, 1, 1, 1, 3, 1, 1, 5, 7, 3, on_or_before = "2025-12-31") |>
  as_gregorian()
#> <gregorian[1]>
#> [1] 2025-Jun-15
```
