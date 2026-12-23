# Changelog

## calcal (development version)

### New features

- Twelve new calendars, each with corresponding `as_` functions and
  `cal_` objects:
  - Akan:
    [`akan_date()`](https://pkg.robjhyndman.com/calcal/reference/akan_date.md).
  - Astronomical Bahá’í, followed since 2015:
    [`astro_bahai_date()`](https://pkg.robjhyndman.com/calcal/reference/bahai.md).
  - Astronomical Hindu solar and lunar:
    [`astro_hindu_solar_date()`](https://pkg.robjhyndman.com/calcal/reference/astro_hindu_solar_date.md)
    and
    [`astro_hindu_lunar_date()`](https://pkg.robjhyndman.com/calcal/reference/astro_hindu_solar_date.md).
  - Aztec Xihuitl, Tonalpohualli and calendar round:
    [`aztec_xihuitl_date()`](https://pkg.robjhyndman.com/calcal/reference/aztec_xihuitl_date.md),
    [`aztec_tonalpohualli_date()`](https://pkg.robjhyndman.com/calcal/reference/aztec_xihuitl_date.md)
    and
    [`aztec_round_date()`](https://pkg.robjhyndman.com/calcal/reference/aztec_xihuitl_date.md).
  - Mayan Haab, Tzolkin and calendar round:
    [`mayan_haab_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md),
    [`mayan_tzolkin_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md)
    and
    [`mayan_round_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_haab_date.md).
  - Observational Islamic and Hebrew with months limited to 30 days:
    [`alt_oislamic_date()`](https://pkg.robjhyndman.com/calcal/reference/islamic.md)
    and
    [`alt_ohebrew_date()`](https://pkg.robjhyndman.com/calcal/reference/hebrew.md).
- [`mayan_year_bearer()`](https://pkg.robjhyndman.com/calcal/reference/mayan_year_bearer.md)
  names the first day of the Mayan year, and
  [`aztec_xiuhmolpilli()`](https://pkg.robjhyndman.com/calcal/reference/aztec_xiuhmolpilli.md)
  names Aztec years.
- [`yom_ha_zikkaron()`](https://pkg.robjhyndman.com/calcal/reference/jewish.md),
  [`sh_ela()`](https://pkg.robjhyndman.com/calcal/reference/jewish.md)
  and
  [`birkath_ha_hama()`](https://pkg.robjhyndman.com/calcal/reference/jewish.md)
  give the dates of more Jewish holidays and special days.
- [`diwali()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  gains a `method` argument, with `method = "sunset"` giving the day on
  which Diwali is usually celebrated.
- [`balinese_date()`](https://pkg.robjhyndman.com/calcal/reference/balinese_date.md)
  gains an `on_or_before` argument, giving a reference date used to
  choose between repeated dates.
- Balinese dates are now printed using the names of the saptawara,
  pancawara and wuku (e.g., Buda-Keliwon-Dunggulan).
- [`hindu_lunar_date()`](https://pkg.robjhyndman.com/calcal/reference/hindu_solar_date.md)
  is now exported.

### Bug fixes

- Impossible dates now give an error for all calendars, rather than
  being converted to a different date.
- Holidays falling on 31 December are no longer omitted (e.g.,
  `ramadan(1997)`).
- Korean dates before year 0 and some Tibetan dates before 167 BCE are
  now converted to the correct day.
- Astronomical calculations for 2051-2150 now include a correction of up
  to two minutes from the [published
  errata](https://www.cs.tau.ac.il/~nachum/calendar-book/fourth-edition/errors.pdf).
- [`as_chinese()`](https://pkg.robjhyndman.com/calcal/reference/chinese.md)
  and
  [`chinese_new_year()`](https://pkg.robjhyndman.com/calcal/reference/chinese_new_year.md)
  now work with dates both before and after 1929
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#28](https://github.com/robjhyndman/calcal/issues/28)).
- [`as_hindu_lunar()`](https://pkg.robjhyndman.com/calcal/reference/hindu_solar_date.md),
  [`as_hindu_solar()`](https://pkg.robjhyndman.com/calcal/reference/hindu_solar_date.md)
  and
  [`as_old_hindu_solar()`](https://pkg.robjhyndman.com/calcal/reference/hindu_solar_date.md)
  no longer give the wrong day for a small proportion of dates, which
  also corrects
  [`diwali()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  in some years.
- [`as_icelandic()`](https://pkg.robjhyndman.com/calcal/reference/icelandic_date.md)
  now gives correct dates when a vector includes both seasons.
- [`as_japanese()`](https://pkg.robjhyndman.com/calcal/reference/chinese.md),
  [`as_korean()`](https://pkg.robjhyndman.com/calcal/reference/chinese.md)
  and
  [`as_vietnamese()`](https://pkg.robjhyndman.com/calcal/reference/chinese.md)
  no longer sometimes give the wrong month near leap months.
- [`as_korean()`](https://pkg.robjhyndman.com/calcal/reference/chinese.md)
  now uses local time in Seoul for dates before April 1908.
- [`as_mayan()`](https://pkg.robjhyndman.com/calcal/reference/mayan_date.md)
  and
  [`mayan_date()`](https://pkg.robjhyndman.com/calcal/reference/mayan_date.md)
  now use the correct place values, and allow uinal 0-17 and tun 0-19
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#30](https://github.com/robjhyndman/calcal/issues/30)).
- [`as_ohebrew()`](https://pkg.robjhyndman.com/calcal/reference/hebrew.md)
  no longer sometimes starts a year a month early, and
  [`as_samaritan()`](https://pkg.robjhyndman.com/calcal/reference/hebrew.md)
  is no longer sometimes a day out.
- [`as_roman()`](https://pkg.robjhyndman.com/calcal/reference/roman.md)
  and
  [`roman_date()`](https://pkg.robjhyndman.com/calcal/reference/roman.md)
  now return objects of class `roman_date` rather than `roman`, which
  clashed with `utils::roman`.
- [`as_tibetan()`](https://pkg.robjhyndman.com/calcal/reference/tibetan_date.md)
  and
  [`tibetan_date()`](https://pkg.robjhyndman.com/calcal/reference/tibetan_date.md)
  now use the correct month names; month 1 is “mchu”
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#29](https://github.com/robjhyndman/calcal/issues/29)).
- [`astronomical_easter()`](https://pkg.robjhyndman.com/calcal/reference/christian.md)
  now returns a date for every year given, not just the first
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#32](https://github.com/robjhyndman/calcal/issues/32)).
- [`day_of_week()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  is no longer a day out for Persian dates.
- [`day_of_year()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  and
  [`days_remaining()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  now give correct results for several calendars, including Bahá’í,
  Chinese and Hebrew.
- [`epiphany()`](https://pkg.robjhyndman.com/calcal/reference/christian.md)
  and the US holiday functions now return a date for every year given,
  not just the first.
- [`full_moons()`](https://pkg.robjhyndman.com/calcal/reference/new_moons.md)
  now uses the actual phase of the moon, which changes about half the
  dates by a day.
- [`mawlid()`](https://pkg.robjhyndman.com/calcal/reference/islamic_holidays.md)
  now uses the correct month, rather than being about a month early.
- [`moonset()`](https://pkg.robjhyndman.com/calcal/reference/sunrise.md)
  no longer gives missing or false times for locations away from
  Greenwich.
- [`new_moons()`](https://pkg.robjhyndman.com/calcal/reference/new_moons.md),
  [`sacred_wednesdays()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  and
  [`unlucky_fridays()`](https://pkg.robjhyndman.com/calcal/reference/us_holidays.md)
  now return dates only in the requested years.
- [`rama()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md) and
  [`shiva()`](https://pkg.robjhyndman.com/calcal/reference/diwali.md)
  are no longer a day late in many years
  ([@mitchelloharawild](https://github.com/mitchelloharawild),
  [\#31](https://github.com/robjhyndman/calcal/issues/31)).
- [`sunrise()`](https://pkg.robjhyndman.com/calcal/reference/sunrise.md)
  and
  [`sunset()`](https://pkg.robjhyndman.com/calcal/reference/sunrise.md)
  now give correct times at high latitudes when several locations are
  used together.
- [`week_of_year()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  now gives an error unless dates are Gregorian or ISO, and
  [`week_of_month()`](https://pkg.robjhyndman.com/calcal/reference/gregorian-parts.md)
  unless dates are Gregorian, as the results were usually meaningless
  for other calendars.
- Other minor bug fixes.

### Minor improvements

- Conversions for the astronomical calendars are much faster.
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
