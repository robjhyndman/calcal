# calcal (development version)

## Breaking changes

- Impossible dates, such as day 30 of a 29-day month, now give an error for all calendars rather than being converted to a different date.
- `week_of_year()` now gives an error unless dates are Gregorian or ISO, and `week_of_month()` gives an error unless dates are Gregorian.
- Roman dates now have class `roman_date` rather than `roman`, which clashed with `utils::roman`.

## New features

- New astronomical Bahá'í calendar, followed since 2015: `astro_bahai_date()`, `as_astro_bahai()` and `cal_astro_bahai`.
- New astronomical Hindu solar and lunar calendars: `astro_hindu_solar_date()`, `astro_hindu_lunar_date()`, and the corresponding `as_` and `cal_` objects.
- New observational Islamic and Hebrew calendars with months limited to 30 days: `alt_oislamic_date()`, `alt_ohebrew_date()`, and the corresponding `as_` and `cal_` objects.
- New Mayan Haab, Tzolkin and calendar round calendars: `mayan_haab_date()`, `mayan_tzolkin_date()`, `mayan_round_date()`, and the corresponding `as_` and `cal_` objects.
- `mayan_year_bearer()` gives the name of the first day of the Mayan year.
- New Aztec Xihuitl, Tonalpohualli and calendar round calendars: `aztec_xihuitl_date()`, `aztec_tonalpohualli_date()`, `aztec_round_date()`, and the corresponding `as_` and `cal_` objects.
- `aztec_xiuhmolpilli()` gives the names of Aztec years.
- New Akan calendar: `akan_date()`, `as_akan()` and `cal_akan`.
- `balinese_date()` has a new argument `on_or_before`, giving a reference date used to choose between repeated dates.
- New Jewish holidays and special days: `yom_ha_zikkaron()`, `sh_ela()` and `birkath_ha_hama()`.
- `diwali()` has a new argument `method`. Use `method = "sunset"` for the day on which Diwali is usually celebrated.
- `hindu_lunar_date()` is now exported.
- `day_of_year()` and `days_remaining()` now work for all calendars with years, except the Roman calendar.

## Minor improvements and fixes

- `mawlid()` now uses the correct month.
  Previously it was about a month early.
- `shiva()` and `rama()` are no longer a day late in many years (@mitchelloharawild, #31).
- `diwali()` is no longer a day late in some years, due to a fix in converting Hindu lunar dates.
- Hindu lunar and solar dates are now correct when an event is within seconds of sunrise (about one date in 7,500).
- Old Hindu solar dates are no longer a day out for one month every 576 years.
- Holidays falling on 31 December are no longer omitted (e.g., `ramadan(1997)`).
- Holiday functions now return no dates when given no years, rather than an error.
- US holidays and `epiphany()` now return a date for every year given, not just the first.
- `astronomical_easter()` now returns a date for every year given, not just the first (@mitchelloharawild, #32).
- `new_moons()`, `unlucky_fridays()` and `sacred_wednesdays()` now return dates only in the requested years.
- `full_moons()` now uses the actual phase of the moon.
  Previously about half the dates were a day out.
- `moonset()` no longer gives missing or false times for locations away from Greenwich.
- `sunrise()` and `sunset()` now give correct times at high latitudes when several locations are used together.
- Mayan long count dates now use the correct place values, and `mayan_date()` allows uinal 0-17 and tun 0-19 (@mitchelloharawild, #30).
- Tibetan month names are no longer off by one; month 1 is now "mchu" (@mitchelloharawild, #29).
- `day_of_week()` is no longer a day out for Persian dates.
- Icelandic dates are now correct when a vector includes both seasons.
- Samaritan dates are no longer sometimes a day out, and observational Hebrew years no longer sometimes start a month early.
- Japanese, Korean and Vietnamese dates near leap months are no longer sometimes converted to the wrong month.
- Korean dates before April 1908 now use local time in Seoul.
- Astronomical calculations for 2051-2150 now include a correction from the [published errata](https://www.cs.tau.ac.il/~nachum/calendar-book/fourth-edition/errors.pdf) of up to two minutes.
- Korean dates before year 0, some Tibetan dates before 167 BCE, and fractional days before day 0 are now converted to the correct day.
- `ohebrew_date()`, `samaritan_date()` and `babylonian_date()` no longer reject some valid dates.
- `as_chinese()` and `chinese_new_year()` now work with dates both before and after 1929 (@mitchelloharawild, #28).
- Conversions for the astronomical calendars are much faster, including the Chinese, Babylonian, observational Hebrew, observational Islamic, Saudi and Samaritan calendars.
- `Date` objects containing a fraction of a day are now rounded down when converted.
- Coptic months Paope and Paone are now abbreviated as "Paop" and "Paon", rather than both being "Pao".
- Bug fixes.
- Documentation improvements.

# calcal 1.0.4

- Fixed test

# calcal 1.0.3

- Bug fixes

# calcal 1.0.2

- Bug fixes

# calcal 1.0.1

- Bug fixes

# calcal 1.0.0

- Initial CRAN submission.
