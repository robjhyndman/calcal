# calcal (development version)

## New features

- Twelve new calendars, each with corresponding `as_` functions and `cal_` objects:
  - Akan: `akan_date()`.
  - Astronomical Bahá'í, followed since 2015: `astro_bahai_date()`.
  - Astronomical Hindu solar and lunar: `astro_hindu_solar_date()` and `astro_hindu_lunar_date()`.
  - Aztec Xihuitl, Tonalpohualli and calendar round: `aztec_xihuitl_date()`, `aztec_tonalpohualli_date()` and `aztec_round_date()`.
  - Mayan Haab, Tzolkin and calendar round: `mayan_haab_date()`, `mayan_tzolkin_date()` and `mayan_round_date()`.
  - Observational Islamic and Hebrew with months limited to 30 days: `alt_oislamic_date()` and `alt_ohebrew_date()`.
- `mayan_year_bearer()` names the first day of the Mayan year, and `aztec_xiuhmolpilli()` names Aztec years.
- `yom_ha_zikkaron()`, `sh_ela()` and `birkath_ha_hama()` give the dates of more Jewish holidays and special days.
- `diwali()` gains a `method` argument, with `method = "sunset"` giving the day on which Diwali is usually celebrated.
- `balinese_date()` gains an `on_or_before` argument, giving a reference date used to choose between repeated dates.
- Balinese dates are now printed using the names of the saptawara, pancawara and wuku (e.g., Buda-Keliwon-Dunggulan).
- `hindu_lunar_date()` is now exported.

## Bug fixes

- Impossible dates now give an error for all calendars, rather than being converted to a different date.
- Holidays falling on 31 December are no longer omitted (e.g., `ramadan(1997)`).
- Korean dates before year 0 and some Tibetan dates before 167 BCE are now converted to the correct day.
- Astronomical calculations for 2051-2150 now include a correction of up to two minutes from the [published errata](https://www.cs.tau.ac.il/~nachum/calendar-book/fourth-edition/errors.pdf).
- `as_chinese()` and `chinese_new_year()` now work with dates both before and after 1929 (@mitchelloharawild, #28).
- `as_hindu_lunar()`, `as_hindu_solar()` and `as_old_hindu_solar()` no longer give the wrong day for a small proportion of dates, which also corrects `diwali()` in some years.
- `as_icelandic()` now gives correct dates when a vector includes both seasons.
- `as_japanese()`, `as_korean()` and `as_vietnamese()` no longer sometimes give the wrong month near leap months.
- `as_korean()` now uses local time in Seoul for dates before April 1908.
- `as_mayan()` and `mayan_date()` now use the correct place values, and allow uinal 0-17 and tun 0-19 (@mitchelloharawild, #30).
- `as_ohebrew()` no longer sometimes starts a year a month early, and `as_samaritan()` is no longer sometimes a day out.
- `as_roman()` and `roman_date()` now return objects of class `roman_date` rather than `roman`, which clashed with `utils::roman`.
- `as_tibetan()` and `tibetan_date()` now use the correct month names; month 1 is "mchu" (@mitchelloharawild, #29).
- `astronomical_easter()` now returns a date for every year given, not just the first (@mitchelloharawild, #32).
- `day_of_week()` is no longer a day out for Persian dates.
- `day_of_year()` and `days_remaining()` now give correct results for several calendars, including Bahá'í, Chinese and Hebrew.
- `epiphany()` and the US holiday functions now return a date for every year given, not just the first.
- `full_moons()` now uses the actual phase of the moon, which changes about half the dates by a day.
- `mawlid()` now uses the correct month, rather than being about a month early.
- `moonset()` no longer gives missing or false times for locations away from Greenwich.
- `new_moons()`, `sacred_wednesdays()` and `unlucky_fridays()` now return dates only in the requested years.
- `rama()` and `shiva()` are no longer a day late in many years (@mitchelloharawild, #31).
- `sunrise()` and `sunset()` now give correct times at high latitudes when several locations are used together.
- `week_of_year()` now gives an error unless dates are Gregorian or ISO, and `week_of_month()` unless dates are Gregorian, as the results were usually meaningless for other calendars.
- Other minor bug fixes.

## Minor improvements

- Conversions for the astronomical calendars are much faster.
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
