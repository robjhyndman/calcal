# Changelog

## calcal (development version)

### Breaking changes

- Impossible dates, such as day 30 of a 29-day month, now give an error
  for all calendars rather than being converted to a different date.
- [`week_of_year()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  now gives an error unless dates are Gregorian or ISO, and
  [`week_of_month()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  gives an error unless dates are Gregorian.
- Roman dates now have class `roman_date` rather than `roman`, which
  clashed with `utils::roman`.

### New features

- New astronomical Bahá’í calendar, followed since 2015:
  [`astro_bahai_date()`](https://pkg.robjhyndman.com/calcal/reference/bahai.md),
  [`as_astro_bahai()`](https://pkg.robjhyndman.com/calcal/reference/bahai.md)
  and `cal_astro_bahai`.
- New astronomical Hindu solar and lunar calendars:
  [`astro_hindu_solar_date()`](https://pkg.robjhyndman.com/calcal/reference/astro_hindu_solar_date.md),
  [`astro_hindu_lunar_date()`](https://pkg.robjhyndman.com/calcal/reference/astro_hindu_solar_date.md),
  and the corresponding `as_` and `cal_` objects.
- New observational Islamic and Hebrew calendars with months limited to
  30 days:
  [`alt_oislamic_date()`](https://pkg.robjhyndman.com/calcal/reference/islamic.md),
  [`alt_ohebrew_date()`](https://pkg.robjhyndman.com/calcal/reference/hebrew.md),
  and the corresponding `as_` and `cal_` objects.
- New Mayan Haab, Tzolkin and calendar round calendars:
  [`mayan_haab_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md),
  [`mayan_tzolkin_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md),
  [`mayan_round_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md),
  and the corresponding `as_` and `cal_` objects.
- [`mayan_year_bearer()`](https://pkg.robjhyndman.com/calcal/reference/mayan_year_bearer.md)
  gives the name of the first day of the Mayan year.
- New Aztec Xihuitl, Tonalpohualli and calendar round calendars:
  [`aztec_xihuitl_date()`](https://pkg.robjhyndman.com/calcal/reference/aztec_xihuitl_date.md),
  [`aztec_tonalpohualli_date()`](https://pkg.robjhyndman.com/calcal/reference/aztec_xihuitl_date.md),
  [`aztec_round_date()`](https://pkg.robjhyndman.com/calcal/reference/aztec_xihuitl_date.md),
  and the corresponding `as_` and `cal_` objects.
- [`aztec_xiuhmolpilli()`](https://pkg.robjhyndman.com/calcal/reference/aztec_xiuhmolpilli.md)
  gives the names of Aztec years.
- New Akan calendar:
  [`akan_date()`](https://pkg.robjhyndman.com/calcal/reference/akan_date.md),
  [`as_akan()`](https://pkg.robjhyndman.com/calcal/reference/akan_date.md)
  and `cal_akan`.
- [`balinese_date()`](https://pkg.robjhyndman.com/calcal/reference/balinese_date.md)
  has a new argument `on_or_before`, giving a reference date used to
  choose between repeated dates.
- New Jewish holidays and special days:
  [`yom_ha_zikkaron()`](https://pkg.robjhyndman.com/calcal/reference/jewish.md),
  [`sh_ela()`](https://pkg.robjhyndman.com/calcal/reference/jewish.md)
  and
  [`birkath_ha_hama()`](https://pkg.robjhyndman.com/calcal/reference/jewish.md).
- [`diwali()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  has a new argument `method`. Use `method = "sunset"` for the day on
  which Diwali is usually celebrated.
- [`hindu_lunar_date()`](https://pkg.robjhyndman.com/calcal/reference/hindu_solar_date.md)
  is now exported.
- [`day_of_year()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  and
  [`days_remaining()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  now work for all calendars with years, except the Roman calendar.

### Minor improvements and fixes

- [`mawlid()`](https://pkg.robjhyndman.com/calcal/reference/islamic_holidays.md)
  now uses the correct month. Previously it was about a month early.
- [`shiva()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  and [`rama()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  are no longer a day late in many years
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#31](https://github.com/robjhyndman/calcal/issues/31)).
- [`diwali()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  is no longer a day late in some years, due to a fix in converting
  Hindu lunar dates.
- Hindu lunar and solar dates are now correct when an event is within
  seconds of sunrise (about one date in 7,500).
- Old Hindu solar dates are no longer a day out for one month every 576
  years.
- Holidays falling on 31 December are no longer omitted (e.g.,
  `ramadan(1997)`).
- Holiday functions now return no dates when given no years, rather than
  an error.
- US holidays and
  [`epiphany()`](https://pkg.robjhyndman.com/calcal/reference/christian.md)
  now return a date for every year given, not just the first.
- [`astronomical_easter()`](https://pkg.robjhyndman.com/calcal/reference/christian.md)
  now returns a date for every year given, not just the first
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#32](https://github.com/robjhyndman/calcal/issues/32)).
- [`new_moons()`](https://pkg.robjhyndman.com/calcal/reference/new_moons.md),
  [`unlucky_fridays()`](https://pkg.robjhyndman.com/calcal/reference/us_holidays.md)
  and
  [`sacred_wednesdays()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  now return dates only in the requested years.
- [`full_moons()`](https://pkg.robjhyndman.com/calcal/reference/new_moons.md)
  now uses the actual phase of the moon. Previously about half the dates
  were a day out.
- [`moonset()`](https://pkg.robjhyndman.com/calcal/reference/sunrise.md)
  no longer gives missing or false times for locations away from
  Greenwich.
- [`sunrise()`](https://pkg.robjhyndman.com/calcal/reference/sunrise.md)
  and
  [`sunset()`](https://pkg.robjhyndman.com/calcal/reference/sunrise.md)
  now give correct times at high latitudes when several locations are
  used together.
- Mayan long count dates now use the correct place values, and
  [`mayan_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_date.md)
  allows uinal 0-17 and tun 0-19
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#30](https://github.com/robjhyndman/calcal/issues/30)).
- Tibetan month names are no longer off by one; month 1 is now “mchu”
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#29](https://github.com/robjhyndman/calcal/issues/29)).
- [`day_of_week()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  is no longer a day out for Persian dates.
- Icelandic dates are now correct when a vector includes both seasons.
- Samaritan dates are no longer sometimes a day out, and observational
  Hebrew years no longer sometimes start a month early.
- Japanese, Korean and Vietnamese dates near leap months are no longer
  sometimes converted to the wrong month.
- Korean dates before April 1908 now use local time in Seoul.
- Astronomical calculations for 2051-2150 now include a correction from
  the [published
  errata](https://www.cs.tau.ac.il/~nachum/calendar-book/fourth-edition/errors.pdf)
  of up to two minutes.
- Korean dates before year 0, some Tibetan dates before 167 BCE, and
  fractional days before day 0 are now converted to the correct day.
- [`ohebrew_date()`](https://pkg.robjhyndman.com/calcal/reference/hebrew.md),
  [`samaritan_date()`](https://pkg.robjhyndman.com/calcal/reference/hebrew.md)
  and
  [`babylonian_date()`](https://pkg.robjhyndman.com/calcal/reference/babylonian_date.md)
  no longer reject some valid dates.
- [`as_chinese()`](https://pkg.robjhyndman.com/calcal/reference/chinese.md)
  and
  [`chinese_new_year()`](https://pkg.robjhyndman.com/calcal/reference/chinese_new_year.md)
  now work with dates both before and after 1929
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#28](https://github.com/robjhyndman/calcal/issues/28)).
- Conversions for the astronomical calendars are much faster, including
  the Chinese, Babylonian, observational Hebrew, observational Islamic,
  Saudi and Samaritan calendars.
- `Date` objects containing a fraction of a day are now rounded down
  when converted.
- Coptic months Paope and Paone are now abbreviated as “Paop” and
  “Paon”, rather than both being “Pao”.
- Bug fixes.
- Documentation improvements.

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
