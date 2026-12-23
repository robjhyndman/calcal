# Mayan year bearers

The year bearer is the Tzolkin name of the first day of the Haab year
containing each date. It is always one of Ik, Manik, Eb and Caban.

## Usage

``` r
mayan_year_bearer(date)
```

## Arguments

- date:

  Vector of dates on some calendar

## Value

A character vector of Tzolkin names, with missing values for dates in
the 5 days at the end of the Haab year (Uayeb).

## See also

[mayan_haab_date](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md)

## Examples

``` r
mayan_year_bearer(gregorian_date(2020:2026, 7, 1))
#> [1] "Caban" "Ik"    "Manik" "Eb"    "Caban" "Ik"    "Manik"
```
