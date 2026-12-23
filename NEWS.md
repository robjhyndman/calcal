# calcal (development version)

* `as_chinese()` and `chinese_new_year()` no longer fail when given dates both before and after 1929 (#28).
* Tibetan month names were off by one; month 1 is now "mchu" (#29).
* Mayan long count dates used the wrong place values for tun and uinal, so most conversions were wrong. `mayan_date()` now allows uinal 0-17 and tun 0-19 (#30).
* `shiva()` and `rama()` were often a day late (#31).
* `astronomical_easter()` now returns a date for every year given, not just the first (#32).
* `mawlid()` used the wrong month, so was about a month early.
* Hindu lunar dates were sometimes converted to the wrong day, which also affected `diwali()` in some years.
* US holidays and `epiphany()` returned `NA` for all but the first year when given several years.
* Holidays falling on 31 December are no longer dropped (e.g., `ramadan(1997)`).
* `moonset()` gave some missing or false times for locations away from Greenwich.
* `full_moons()` now uses the actual phase of the moon; previously about half the dates were a day out.
* `day_of_week()` was a day out for Persian dates.
* Samaritan dates were sometimes a day out.
* Icelandic dates were wrong when a vector included both seasons.
* Japanese, Korean and Vietnamese dates near some leap months were converted to the wrong month.
* Roman dates now have class `roman_date` rather than `roman`, as they clashed with the `utils::roman` class and could not be printed.
* `day_of_year()` and `days_remaining()` now work for all calendars with years, except the Roman calendar which gives an error.
* Converting dates to and from the astronomical calendars is much faster, especially for the Babylonian, observational Hebrew, observational Islamic, Saudi and Samaritan calendars.
* Astronomical calculations for 2051-2150 were up to two minutes out, due to an error in the original code that is corrected in the [published errata](https://www.cs.tau.ac.il/~nachum/calendar-book/fourth-edition/errors.pdf).
* Korean dates before April 1908 now use local time in Seoul.
* Observational Hebrew years sometimes started a month early.
* `new_moons()`, `unlucky_fridays()` and `sacred_wednesdays()` now only return dates in the requested years.
* `week_of_year()` now gives an error unless dates are Gregorian or ISO, and `week_of_month()` gives an error unless dates are Gregorian. Previously, some other calendars gave meaningless results.
* `as.Date()` now works for empty and missing dates, and for years before 0 or after 9999.
* `sunrise()` and `sunset()` gave wrong times at high latitudes when several locations were used together.
* Times are no longer shown with 60 seconds, and `as_time_of_day()` no longer fails for some exact times.
* Vectors containing only missing dates now work for all calendars.
* `hindu_lunar_date()` is now exported.
* Impossible dates that were previously converted to a different date now give an error. This affects the ISO, Roman, Coptic, Ethiopic, Islamic, observational Islamic, Saudi, Babylonian, Persian, Bahá'í, French, Tibetan, Julian, Chinese, Japanese, Korean, Vietnamese, Hindu and Icelandic calendars.
* Vectors of Roman dates can now include both leap days and other days.
* `ohebrew_date()`, `samaritan_date()` and `babylonian_date()` no longer reject some valid dates.
* Korean dates in years before 0 were converted to the wrong day.
* Converting a fractional day number before day 0 to a date now gives the day it is in, not the following day.
* The error for Hebrew dates with too many months now lists the invalid years, not the valid ones.
* Corrected the spelling of Icelandic weekdays.
* The Coptic months Paope and Paone are now abbreviated as "Paop" and "Paon", rather than both being "Pao".
* A few Tibetan dates before 167 BCE were a month early.
* Conversions to and from the Chinese, Japanese, Korean and Vietnamese calendars are much faster for dates that are far apart.

# calcal 1.0.4
* Fixed test

# calcal 1.0.3
* Bug fixes

# calcal 1.0.2
* Bug fixes

# calcal 1.0.1
* Bug fixes

# calcal 1.0.0
* Initial CRAN submission.
