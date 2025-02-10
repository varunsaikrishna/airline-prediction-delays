# ========================================================================================
# predictDelays – generate delay probability predictions for a single flight
# Author: Varun
#
# Description:
#   Takes a trained classification model and a set of flight parameters, then returns
#   the predicted class probabilities for that flight.  Acts as the primary inference
#   interface used by the end-user-facing application.
#
# Inputs:
#   model             – a trained caret model object
#   month             – integer month (1 = January … 12 = December)
#   day_of_month      – integer day of the month (1–31)
#   day_of_week       – character string, e.g. "Monday", "Saturday"
#   carrier           – character string carrier name, e.g. "American"
#   origin_airport_id – numeric DOT airport ID for the departure airport
#   dest_airport_id   – numeric DOT airport ID for the arrival airport
#   departure_time    – scheduled departure time in HHMM format (e.g. 800 = 08:00)
#   arrival_time      – scheduled arrival time in HHMM format
#   flight_duration   – scheduled elapsed time in minutes
#   distance          – route distance in miles
#
# Output:
#   Named numeric vector of class probabilities (one entry per delay category).
# ========================================================================================
predictDelays <- function(model,
                          month,
                          day_of_month,
                          day_of_week,
                          carrier,
                          origin_airport_id,
                          dest_airport_id,
                          departure_time,
                          arrival_time,
                          flight_duration,
                          distance) {

  # Mapping from carrier full names to numeric codes
  carrier_dict <- list(
    "Endeavor"   = 1,
    "American"   = 2,
    "Alaska"     = 3,
    "JetBlue"    = 4,
    "Delta"      = 5,
    "ExpressJet" = 6,
    "Frontier"   = 7,
    "AirTran"    = 8,
    "Hawaiian"   = 9,
    "Envoy"      = 10,
    "SkyWest"    = 11,
    "United"     = 12,
    "US Airways" = 13,
    "Virgin"     = 14,
    "Southwest"  = 15,
    "Mesa"       = 16
  )
  carrier_num <- carrier_dict[[carrier]]

  # Mapping from day-of-week strings to numeric codes
  day_of_week_dict <- list(
    "Monday"    = 1,
    "Tuesday"   = 2,
    "Wednesday" = 3,
    "Thursday"  = 4,
    "Friday"    = 5,
    "Saturday"  = 6,
    "Sunday"    = 7
  )
  day_of_week_num <- day_of_week_dict[[day_of_week]]

  # Generate predictions using the test set (placeholder implementation)
  # -> Future work: construct a single-row data frame from the input parameters,
  #    run it through preprocess() and engineerFeatures(), then call predict().
  predictions <- predict(model, newdata = ohe.testdf, type = "prob")
  return(predictions[1, ])
}
