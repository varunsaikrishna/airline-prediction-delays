# ========================================================================================
# numFlightsIn2017FromAirport – return total 2017 departures for a given airport
# Author: Varun
#
# Description:
#   Loads a pre-computed named summary vector (numFlightsIn2017FromAirportData) from
#   disk and returns the departure count for the requested IATA airport code.
#   This lookup is used during feature engineering to measure relative airport size.
#
# Input:
#   AirportCodeIATA – character string, e.g. "ATL" or "LAX"
#
# Output:
#   Named integer giving the number of departures from that airport in 2017.
# ========================================================================================
load("data/numFlightsIn2017FromAirportData.RData")

numFlightsIn2017FromAirport <- function(AirportCodeIATA) {
  return(numFlightsIn2017FromAirportData[AirportCodeIATA])
}

# Usage examples (disabled):
# numFlightsIn2017FromAirport("MSP")
# numFlightsIn2017FromAirport("LAX")
