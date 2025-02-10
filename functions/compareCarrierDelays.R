# ========================================================================================
# compareCarrierDelays – compare predicted delay probabilities across all carriers
#                        for a user-specified route and date/time combination
# Author: Varun
#
# Description:
#   For a given origin–destination pair and flight parameters, this function:
#     1. Identifies all carriers that operated the route in 2017.
#     2. Constructs a synthetic flight record for each carrier with the given inputs.
#     3. Runs the trained XGBoost model to predict each carrier's delay probability.
#     4. Plots side-by-side bar charts: delay probability vs. 2017 flight volume.
#
# Inputs:
#   origin        – IATA airport code string, e.g. "ATL"
#   dest          – IATA airport code string, e.g. "LAX"
#   month         – abbreviated month string, e.g. "Apr"
#   day_of_month  – integer day (1–31)
#   day_of_week   – abbreviated weekday string, e.g. "Sat"
#   dept_time     – scheduled departure time in HHMM format
#   arr_time      – scheduled arrival time in HHMM format
# ========================================================================================

# Default test values ====================================================================
origin       <- "ATL"
dest         <- "LAX"
month        <- "Apr"
day_of_month <- 15
day_of_week  <- "Sat"
dept_time    <- 1650
arr_time     <- 1851

# Dependencies ===========================================================================
source("scripts/loadLibraries.R")
source("scripts/sourceFunctions.R")
load("data/numOfFlightsByCarrierForEachAirport.RData")
load("models/fit.xgb.300k_data_2017_resampled_balancedacc.RData")
load("data/Flight_Data_2017.RData")
set.seed(7)
default.flights.raw.data <- sample_n(data_2017, 300000)

# IATA codes for all carriers in the dataset
carrierCodes <- c("AA", "AS", "B6", "DL", "EV", "F9", "HA", "NK", "OO", "UA", "VX", "WN")

# Month name to integer mapping
month_dict <- list(
  "Jan" = 1, "Feb" = 2, "Mar" = 3,  "Apr" = 4,
  "May" = 5, "Jun" = 6, "Jul" = 7,  "Aug" = 8,
  "Sep" = 9, "Oct" = 10, "Nov" = 11, "Dec" = 12
)

# Day-of-week name to integer mapping
day_of_week_dict <- list(
  "Mon" = 1, "Tue" = 2, "Wed" = 3, "Thu" = 4,
  "Fri" = 5, "Sat" = 6, "Sun" = 7, "Unknown" = 9
)

# Carrier IATA code to full name mapping
carrier_dict <- list(
  "AA" = "American Airlines Inc.",
  "AS" = "Alaska Airlines Inc.",
  "B6" = "JetBlue Airlines",
  "DL" = "Delta Air Lines Inc.",
  "EV" = "ExpressJet Airlines Inc.",
  "F9" = "Frontier Airlines Inc.",
  "HA" = "Hawaiian Airlines Inc.",
  "NK" = "Spirit Air Lines",
  "OO" = "SkyWest Airlines Inc.",
  "UA" = "United Air Lines Inc.",
  "VX" = "Virgin America",
  "WN" = "Southwest Airlines Co."
)

# ========================================================================================
# Function definition
# ========================================================================================
compareCarrierDelays <- function(origin,
                                 dest,
                                 month,
                                 day_of_month,
                                 day_of_week,
                                 dept_time,
                                 arr_time) {

  origin_id <- lookupAirportDataIATA(origin, RETURN = "AIRPORT_ID")
  dest_id   <- lookupAirportDataIATA(dest,   RETURN = "AIRPORT_ID")

  # Filter 2017 flight data to the requested route
  d.2017           <- data_2017
  d.origin.dest    <- d.2017[d.2017$ORIGIN_AIRPORT_ID == origin_id &
                              d.2017$DEST_AIRPORT_ID   == dest_id, ]
  d.origin.dest.delayed <- d.origin.dest[d.origin.dest$ARR_DEL15 == 1, ]

  # Identify carriers that flew this route in 2017
  carriers.on.route  <- data.frame(count(d.origin.dest,         CARRIER))
  delays.on.route    <- data.frame(count(d.origin.dest.delayed, CARRIER))
  numCarriersToCompare <- length(carriers.on.route$CARRIER)
  carriers             <- carriers.on.route$CARRIER

  # Route-level delay statistics
  numFlightsOnRoute   <- nrow(d.origin.dest)
  numDelayedOnRoute   <- nrow(d.origin.dest.delayed)
  percDelayedOnRoute  <- if (numFlightsOnRoute != 0)
    numDelayedOnRoute / numFlightsOnRoute else NA

  # Build one synthetic flight record per carrier
  distance         <- as.numeric(d.origin.dest[1, "DISTANCE"])
  month_num        <- month_dict[[month]]
  day_of_week_num  <- day_of_week_dict[[day_of_week]]

  d <- default.flights.raw.data[seq_len(numCarriersToCompare), ]
  d$MONTH             <- rep(month_num,        numCarriersToCompare)
  d$DAY_OF_MONTH      <- rep(day_of_month,     numCarriersToCompare)
  d$DAY_OF_WEEK       <- rep(day_of_week_num,  numCarriersToCompare)
  d$CARRIER           <- carriers
  d$ORIGIN_AIRPORT_ID <- rep(origin_id,        numCarriersToCompare)
  d$DEST_AIRPORT_ID   <- rep(dest_id,          numCarriersToCompare)
  d$CRS_DEP_TIME      <- rep(dept_time,        numCarriersToCompare)
  d$CRS_ARR_TIME      <- rep(arr_time,         numCarriersToCompare)
  d$DISTANCE          <- rep(distance,         numCarriersToCompare)

  # Preprocess and engineer features
  # -> Bind with the full raw dataset before preprocessing so that one-hot encoding
  #    captures all factor levels (preprocessing fails with a single factor level).
  d       <- preprocess(rbind(d, default.flights.raw.data))
  d       <- d[seq_len(numCarriersToCompare), ]
  d.clean <- clean(d)

  d.out     <- engineerFeatures(d.clean, ohe = FALSE)
  d.out     <- d.out[seq_len(numCarriersToCompare), ]
  d.out.ohe <- engineerFeatures(d.clean, ohe = TRUE)
  d.out.ohe <- d.out.ohe[seq_len(numCarriersToCompare), ]

  # Predict delay probability for each carrier
  predictions <- predict(fit.xgb.300k, d.out.ohe, type = "prob")

  # Colour bars: green for predicted on-time, red for predicted delay
  goodColor  <- "green"
  badColor   <- "red"
  delayColors <- rep("gray", numCarriersToCompare)
  for (i in seq_len(numCarriersToCompare)) {
    delayColors[i] <- if (predictions$delay[i] > 0.5) badColor else goodColor
  }

  # Side-by-side bar charts: delay probability (left) and 2017 flight volume (right)
  par(mfrow = c(1, 2))
  par(mar = c(5, 10, 5, 2))
  barplot(
    predictions$delay,
    horiz     = TRUE,
    las       = 1,
    main      = paste(origin, "to", dest, "\n",
                      day_of_week, month, day_of_month, "\n",
                      dept_time, "to", arr_time),
    xlab      = "Delay Probability\n(Red = Delay, Green = On-time)",
    names.arg = carrier_dict[carriers],
    col       = delayColors,
    cex.names = 1.0,
    xlim      = c(0, 1)
  )
  par(mar = c(5, 2, 5, 10))
  barplot(
    carriers.on.route$n,
    horiz     = TRUE,
    las       = 1,
    main      = paste(origin, "to", dest, "\n2017"),
    xlab      = "Number of Flights in 2017",
    col       = rep("gray", numCarriersToCompare),
    cex.names = 1.0
  )
}

# ========================================================================================
# Test cases
# ========================================================================================
compareCarrierDelays(
  origin       = "MSP",
  dest         = "SFO",
  month        = "Jan",
  day_of_month = 8,
  day_of_week  = "Wed",
  dept_time    = 0600,
  arr_time     = 0900
)

compareCarrierDelays(
  origin       = "ATL",
  dest         = "LAX",
  month        = "Apr",
  day_of_month = 28,
  day_of_week  = "Sat",
  dept_time    = 1250,
  arr_time     = 1451
)
