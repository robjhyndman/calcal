# Changelog

## calcal (development version)

- [`as_chinese()`](https://pkg.robjhyndman.com/calcal/reference/chinese.md)
  and
  [`chinese_new_year()`](https://pkg.robjhyndman.com/calcal/reference/chinese_new_year.md)
  no longer fail when given dates both before and after 1929
  ([\#28](https://github.com/robjhyndman/calcal/issues/28)).
- Tibetan month names were off by one; month 1 is now “mchu”
  ([\#29](https://github.com/robjhyndman/calcal/issues/29)).
- Mayan long count dates used the wrong place values for tun and uinal,
  so most conversions were wrong.
  [`mayan_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_date.md)
  now allows uinal 0-17 and tun 0-19
  ([\#30](https://github.com/robjhyndman/calcal/issues/30)).
- [`shiva()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  and [`rama()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  were often a day late
  ([\#31](https://github.com/robjhyndman/calcal/issues/31)).
- [`astronomical_easter()`](https://pkg.robjhyndman.com/calcal/reference/christian.md)
  now returns a date for every year given, not just the first
  ([\#32](https://github.com/robjhyndman/calcal/issues/32)).

## calcal 1.0.4

CRAN release: 2026-02-28

- Fixed test

## calcal 1.0.3

CRAN release: 2026-02-25

- Bug fixes

## calcal 1.0.2

CRAN release: 2026-02-10

- Bug fixes

## calcal 1.0.1

CRAN release: 2026-01-09

- Bug fixes

## calcal 1.0.0

CRAN release: 2025-07-22

- Initial CRAN submission.
