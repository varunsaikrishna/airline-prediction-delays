# ========================================================================================
# Time conversion utilities – HHMM integer to minutes after midnight
# Author: Varun
#
# toMinutesAfterMidnight        – converts HHMM to total minutes since 00:00
# toMinutesAfterMidnightSquared – returns the squared value of the above
#
# These derived features help linear models capture non-linear time-of-day effects
# on flight delays without requiring explicit polynomial terms.
#
# Examples:
#   toMinutesAfterMidnight(130)   ->  90   (01:30 = 90 minutes after midnight)
#   toMinutesAfterMidnight(0)     ->   0
#   toMinutesAfterMidnight(1200)  -> 720
#   toMinutesAfterMidnight(2359)  -> 1439
# ========================================================================================
toMinutesAfterMidnight <- function(time2400) {
  time2400            <- as.numeric(time2400)
  minutesAfterHour    <- time2400 %% 100
  hour                <- floor(time2400 / 100)
  minutesAfterMidnight <- 60 * hour + minutesAfterHour
  return(minutesAfterMidnight)
}

toMinutesAfterMidnightSquared <- function(time2400) {
  time2400            <- as.numeric(time2400)
  minutesAfterHour    <- time2400 %% 100
  hour                <- floor(time2400 / 100)
  minutesAfterMidnight <- 60 * hour + minutesAfterHour
  return(minutesAfterMidnight * minutesAfterMidnight)
}

# Spot-checks (disabled):
# toMinutesAfterMidnight(130)        # expected: 90
# toMinutesAfterMidnight(0)          # expected: 0
# toMinutesAfterMidnight(1200)       # expected: 720
# toMinutesAfterMidnight(2359)       # expected: 1439
# toMinutesAfterMidnightSquared(130) # expected: 8100
