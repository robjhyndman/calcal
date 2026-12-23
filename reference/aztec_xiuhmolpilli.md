# Aztec year names

Years in the 52-year Aztec cycle (Xiuhmolpilli) are named using the
Tonalpohualli date of the last day of the 18th month of the Xihuitl
year. The name is always one of Calli, Tochtli, Acatl and Tecpatl.

## Usage

``` r
aztec_xiuhmolpilli(date)
```

## Arguments

- date:

  Vector of dates on some calendar

## Value

A character vector of year names, with missing values for dates in the 5
days at the end of the Xihuitl year (Nemontemi).

## See also

[aztec_xihuitl_date](https://pkg.robjhyndman.com/calcal/reference/aztec_xihuitl_date.md)

## Examples

``` r
aztec_xiuhmolpilli(julian_date(1519:1521, 8, 13))
#> [1] "1-Acatl"   "2-Tecpatl" "3-Calli"  
```
