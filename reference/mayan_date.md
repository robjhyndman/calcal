# Mayan calendar dates

There are three Mayan calendars: the famous "long count" calendar, the
"Haab" calendar, and the "Tzolkin" calendar. Only long count dates
identify unique days. For the others, see
[`mayan_haab_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md).

## Usage

``` r
mayan_date(
  baktun = integer(),
  katun = integer(),
  tun = integer(),
  uinal = integer(),
  kin = integer()
)

as_mayan(date)
```

## Arguments

- baktun:

  Numeric vector

- katun:

  Numeric vector

- tun:

  Numeric vector

- uinal:

  Numeric vector

- kin:

  Numeric vector

- date:

  Vector of dates on some calendar

## Value

A mayan vector object

## Details

The Mayan long count calendar is a vigesimal (base-20) calendar with
five components: kin (1 day), uinal (20 kin), tun (18 uinal), katun (20
tun), and baktun (20 katun). So each baktun is 20x18x20x20 = 144,000
days (approximately 394 years).

## See also

[cal_mayan](https://pkg.robjhyndman.com/calcal/reference/new_calendar.md),
[mayan_haab_date](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md)

## Examples

``` r
gregorian_date(2012, 12, 10:30) |>
  as_mayan()
#> <mayan[21]>
#>  [1] 12-19-19-17-09 12-19-19-17-10 12-19-19-17-11 12-19-19-17-12 12-19-19-17-13
#>  [6] 12-19-19-17-14 12-19-19-17-15 12-19-19-17-16 12-19-19-17-17 12-19-19-17-18
#> [11] 12-19-19-17-19 13-00-00-00-00 13-00-00-00-01 13-00-00-00-02 13-00-00-00-03
#> [16] 13-00-00-00-04 13-00-00-00-05 13-00-00-00-06 13-00-00-00-07 13-00-00-00-08
#> [21] 13-00-00-00-09
```
