# Code that needs to be processed last

BAHAI_LOCATION <- location(
  angle(35.696111, 0, 0),
  angle(51.423056, 0, 0),
  mt(0),
  3.5
)

# Precession at the autumn equinox of 285 CE. This differs from Calendrica 4.0,
# which uses Mesha Samkranti of 285 CE. See item 16 of the errata at
# https://www.cs.tau.ac.il/~nachum/calendar-book/fourth-edition/errors.pdf
SIDEREAL_START <- 336.1432797931142 # precession(solar_longitude_after(
# AUTUMN, vec_data(julian_date(ce(285), SEPTEMBER, 1))
# ))
