# ========================================================================================
# Script to analyse the full 2017 flight dataset and compute per-airport flight counts
# Author: Varun
# ========================================================================================

# Load data ==============================================================================
load("data/Flight_Data_2017_Sampled.RData")
load("IgnoredFiles/data_2017_appended.RData")

# Load libraries and functions ===========================================================
source("scripts/loadLibraries.R")
source("functions/trainModel.R")
source("functions/lookupAirportData.R")
source("functions/preprocess.R")
source("functions/clean.R")
source("functions/engineerFeatures.R")
source("functions/splitIntoTrainAndTest.R")
source("functions/analyzeCausesOfDelay.R")
source("functions/UnivariateAnalysis.R")
source("functions/multivariateAnalysis.R")
source("functions/predictDelays.R")
source("functions/max_num_flights.R")
source("functions/displayDelayProbabilities.R")
source("functions/appendAirportData.R")
source("functions/resample.R")

# Preprocess and append extra columns to the full dataset
# (Steps below are commented out since the preprocessed file is loaded directly)
# preprocessed.data <- preprocess(data_2017)
# data <- preprocessed.data
# data <- appendAirportData(data, "AIRPORT",                       factor = TRUE)
# data <- appendAirportData(data, "AIRPORT_STATE_NAME",            factor = TRUE)
# data <- appendAirportData(data, "AIRPORT_COUNTRY_NAME",          factor = TRUE)
# data <- appendAirportData(data, "DISPLAY_AIRPORT_NAME",          factor = TRUE)
# data <- appendAirportData(data, "DISPLAY_CITY_MARKET_NAME_FULL", factor = TRUE)
# data_2017_appended <- data
# save(data_2017_appended, file = "IgnoredFiles/data_2017_appended.RData")

# Explore structure of the appended dataset ==============================================
str(data_2017_appended)

# Count total departures per origin airport across 2017 and save the summary
Airports <- data_2017_appended$ORIGIN_AIRPORT
numFlightsIn2017FromAirportData <- summary(Airports)
save(numFlightsIn2017FromAirportData,
     file = "data/numFlightsIn2017FromAirportData.RData")

# Visualise the number of departures per airport in ascending order
plot(
  sort(summary(factor(Airports))),
  ylab = "Number of Flights",
  xlab = "Airport",
  main = "Number of Flights for Each Airport in 2017\nIn Increasing Order"
)
sort(summary(factor(Airports)))

# Spot-check a few major airports by IATA code
lookupAirportDataIATA(AIRPORT = "ATL", RETURN = "DISPLAY_AIRPORT_NAME")
lookupAirportDataIATA(AIRPORT = "ORD", RETURN = "DISPLAY_AIRPORT_NAME")
lookupAirportDataIATA(AIRPORT = "DEN", RETURN = "DISPLAY_AIRPORT_NAME")
lookupAirportDataIATA(AIRPORT = "LAX", RETURN = "DISPLAY_AIRPORT_NAME")
lookupAirportDataIATA(AIRPORT = "DFW", RETURN = "DISPLAY_AIRPORT_NAME")

# Flight counts by airport in the 10k sampled dataset ===================================
Airports2 <- data_2017_10000$ORIGIN_AIRPORT_ID
numFlightsFromAirportData_10000 <- summary(factor(Airports2))
numFlightsFromAirportData_10000
plot(
  sort(numFlightsFromAirportData_10000),
  xlab = "Airport ID",
  main = "Number of Flights for Each Airport in 10k Sample\nIn Increasing Order"
)
str(numFlightsFromAirportData_10000)
