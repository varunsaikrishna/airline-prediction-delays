# ========================================================================================
# Utility functions to subset flight data by airport and carrier
# Author: Varun
# ========================================================================================
source("functions/lookupAirportData.R")

# Return all flights departing from a given airport (IATA code)
flightsOriginatingFromAirport <- function(airport, data) {
  AIRPORT_ID     <- lookupAirportDataIATA(airport, "AIRPORT_ID")
  flights.subset <- data[data$ORIGIN_AIRPORT_ID == AIRPORT_ID, ]
  return(flights.subset)
}

# Return all flights operated by a given carrier code
flightsByCarrier <- function(carrier, data) {
  flights.subset <- data[data$CARRIER == carrier, ]
  return(flights.subset)
}

# Return flights that depart from a given airport and are operated by a given carrier
flightsFromAirportByCarrier <- function(airport, carrier, data) {
  AIRPORT_ID     <- lookupAirportDataIATA(airport, "AIRPORT_ID")
  index          <- (data$ORIGIN_AIRPORT_ID == AIRPORT_ID) & (data$CARRIER == carrier)
  flights.subset <- data[index, ]
  return(flights.subset)
}

# Usage examples (disabled):
# airport          <- "MSP"
# flightsFromAirport <- flightsOriginatingFromAirport(airport, data)
# length(flightsFromAirport$CARRIER)
