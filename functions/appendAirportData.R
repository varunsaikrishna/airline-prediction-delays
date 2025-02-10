# ========================================================================================
# Append airport metadata columns to a flight data frame
# Author: Varun
# Description: Looks up a specified column from Airport_Data.csv for both the origin
#              and destination airport, then appends the resulting columns to the data.
# ========================================================================================
appendAirportData <- function(data, columnName, factor) {
  originAirportIDs <- data$ORIGIN_AIRPORT_ID
  destAirportIDs   <- data$DEST_AIRPORT_ID

  if (factor == TRUE) {
    newOriginColumn <- as.factor(lookupAirportData(originAirportIDs, columnName))
    newDestColumn   <- as.factor(lookupAirportData(destAirportIDs,   columnName))
  } else {
    newOriginColumn <- as.numeric(lookupAirportData(originAirportIDs, columnName))
    newDestColumn   <- as.numeric(lookupAirportData(destAirportIDs,   columnName))
  }

  output.data   <- cbind(data, newOriginColumn, newDestColumn)
  old.col.names <- names(data)
  new.col.names <- c(old.col.names,
                     paste0("ORIGIN_", columnName),
                     paste0("DEST_",   columnName))
  output.data <- setNames(output.data, new.col.names)
  return(output.data)
}
