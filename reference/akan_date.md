# Akan calendar dates

The Akan people of West Africa use a cycle of 42 days, combining 6
prefixes with 7 stems that change together each day. The stems
correspond to the days of the week, starting on Wednesday.

## Usage

``` r
akan_date(prefix = integer(), stem = integer(), on_or_before)

as_akan(date)
```

## Arguments

- prefix:

  Numeric vector of prefixes (1 = Nwona, 2 = Nkyi, 3 = Kuru, 4 = Kwa, 5
  = Mono, 6 = Fo)

- stem:

  Numeric vector of stems (1 = Wukuo, 2 = Yaw, 3 = Fie, 4 = Memene, 5 =
  Kwasi, 6 = Dwo, 7 = Bene)

- on_or_before:

  Reference dates on any calendar

- date:

  Vector of dates on some calendar

## Value

An akan vector object

## Details

The cycles are unnumbered, so an Akan date does not identify a unique
day. Instead, `akan_date()` returns the latest matching day on or before
a reference date. No reference date is needed when converting from
another calendar.

## See also

[cal_akan](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md)

## Examples

``` r
gregorian_date(2025, 6, 1:10) |>
  as_akan()
#> <akan[10]>
#>  [1] Kwa-Kwasi   Mono-Dwo    Fo-Bene     Nwona-Wukuo Nkyi-Yaw    Kuru-Fie   
#>  [7] Kwa-Memene  Mono-Kwasi  Fo-Dwo      Nwona-Bene 
akan_date(3, 5, on_or_before = "2025-12-31") |>
  as_gregorian()
#> <gregorian[1]>
#> [1] 2025-Dec-21
```
