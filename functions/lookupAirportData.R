# ========================================================================================
# Airport data lookup utilities
# Author: Varun
#
# lookupAirportData      – look up any Airport_Data column by numeric AIRPORT_ID
# lookupAirportDataIATA  – look up any Airport_Data column by IATA code string
# lookupLatitude         – convenience wrapper for latitude lookup by AIRPORT_ID
# lookupLongitude        – convenience wrapper for longitude lookup by AIRPORT_ID
#
# Example usage:
#   airport.name <- lookupAirportData(11057, RETURN = "DISPLAY_AIRPORT_NAME")
#   lat          <- lookupLatitude(11057)
#   long         <- lookupLongitude(11057)
# ========================================================================================

# Load the static airport reference table once at source time
airportData      <- read.csv("data/Airport_Data.csv", header = TRUE, stringsAsFactors = FALSE)
AIRPORT_ID_LIST  <- airportData$AIRPORT_ID
AIRPORT_LIST     <- airportData$AIRPORT
LATITUDE_LIST    <- airportData$LATITUDE
LONGITUDE_LIST   <- airportData$LONGITUDE

# ========================================================================================
# Function definitions
# ========================================================================================

# Look up a column value by numeric AIRPORT_ID
lookupAirportData <- function(AIRPORT_ID, RETURN) {
  row.index          <- match(AIRPORT_ID, AIRPORT_ID_LIST)
  column.of.interest <- airportData[, RETURN]
  return(column.of.interest[row.index])
}

# Look up a column value by IATA airport code string
lookupAirportDataIATA <- function(AIRPORT, RETURN) {
  row.index          <- match(AIRPORT, AIRPORT_LIST)
  column.of.interest <- airportData[, RETURN]
  return(column.of.interest[row.index])
}

# Return the latitude for a given numeric AIRPORT_ID
lookupLatitude <- function(AIRPORT_ID) {
  row.index <- match(AIRPORT_ID, AIRPORT_ID_LIST)
  return(LATITUDE_LIST[row.index])
}

# Return the longitude for a given numeric AIRPORT_ID
lookupLongitude <- function(AIRPORT_ID) {
  row.index <- match(AIRPORT_ID, AIRPORT_ID_LIST)
  return(LONGITUDE_LIST[row.index])
}

# ========================================================================================
# Self-tests – run when this file is sourced to verify correctness
# ========================================================================================
permissible.error <- 0.0000001

test.lat                        <- lookupAirportData(11057, RETURN = "LATITUDE")
test.long                       <- lookupAirportData(11057, RETURN = "LONGITUDE")
test.DISPLAY_AIRPORT_NAME       <- lookupAirportData(11057, RETURN = "DISPLAY_AIRPORT_NAME")
test.DISPLAY_AIRPORT_CITY_NAME  <- lookupAirportData(11057, RETURN = "DISPLAY_AIRPORT_CITY_NAME_FULL")
test.AIRPORT_COUNTRY_NAME       <- lookupAirportData(11057, RETURN = "AIRPORT_COUNTRY_NAME")

if (abs(test.lat  - 35.21916667)     < permissible.error &&
    abs(test.long - (-80.9358333))   < permissible.error &&
    test.DISPLAY_AIRPORT_NAME       == "Douglas Municipal"  &&
    test.DISPLAY_AIRPORT_CITY_NAME  == "Charlotte, NC"      &&
    test.AIRPORT_COUNTRY_NAME       == "United States") {
  cat("lookupAirportData function test passed\n")
} else {
  cat("lookupAirportData function test failed\n")
}

test.lat2 <- lookupLatitude(11058)
if (abs(test.lat2 - 39.26194444) < permissible.error) {
  cat("lookupLatitude function test passed\n")
} else {
  cat("lookupLatitude function test failed\n")
}

test.long2 <- lookupLongitude(11058)
if (abs(test.long2 - (-85.89638889)) < permissible.error) {
  cat("lookupLongitude function test passed\n")
} else {
  cat("lookupLongitude function test failed\n")
}
