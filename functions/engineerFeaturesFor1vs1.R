# ========================================================================================
# Feature Engineering for One-vs-One Multi-class Classification
# Author: Varun
# Inputs:
#   data : preprocessed flight data frame
# Output:
#   List of binary index vectors, one per delay-group class pair (work in progress).
# ========================================================================================
engineerFeaturesFor1vs1 <- function(data) {

  included.features <- c(
    "DELAY_GROUPS",
    "MONTH",
    "DAY_OF_MONTH",
    "DAY_OF_WEEK",
    "CARRIER",
    "ORIGIN_AIRPORT_ID",
    "DEST_AIRPORT_ID",
    "CRS_DEP_TIME",
    "CRS_ARR_TIME",
    # "CRS_ELAPSED_TIME",  # removed; redundant with DISTANCE
    "DISTANCE",
    "ORIGIN_AIRPORT_LAT",
    "ORIGIN_AIRPORT_LONG",
    "DEST_AIRPORT_LAT",
    "DEST_AIRPORT_LONG",
    "ORIGIN_AIRPORT_STATE_NAME",
    "DEST_AIRPORT_STATE_NAME"
    # "ORIGIN_DISPLAY_CITY_MARKET_NAME_FULL",
    # "DEST_DISPLAY_CITY_MARKET_NAME_FULL"
  )

  data.subset <- data[included.features]

  # One-hot encode all factor columns
  # -> Airport IDs are temporarily cast to numeric so they are treated as continuous
  #    during OHE, then restored to factor afterwards.
  data.subset$ORIGIN_AIRPORT_ID <- as.numeric(data.subset$ORIGIN_AIRPORT_ID)
  data.subset$DEST_AIRPORT_ID   <- as.numeric(data.subset$DEST_AIRPORT_ID)
  dmy      <- dummyVars(" ~ .", data = data.subset)
  data.ohe <- data.frame(predict(dmy, newdata = data.subset))
  data.subset$ORIGIN_AIRPORT_ID <- as.factor(data.subset$ORIGIN_AIRPORT_ID)
  data.subset$DEST_AIRPORT_ID   <- as.factor(data.subset$DEST_AIRPORT_ID)

  # Build binary row indices for each delay class
  d      <- data.ohe
  index1 <- d$DELAY_GROUPS.no_delay              > 0
  index2 <- d$DELAY_GROUPS.delay.1.to.15.mins    > 0
  index3 <- d$DELAY_GROUPS.delay.16.to.30.mins   > 0
  index4 <- d$DELAY_GROUPS.delay.30.to.45.mins   > 0
  index5 <- d$DELAY_GROUPS.delay.46.to.60.mins   > 0
  index6 <- d$DELAY_GROUPS.delay.60.to.120.mins  > 0
  index7 <- d$DELAY_GROUPS.delay.121.mins.or.more > 0

  # Example 1-vs-1 subset (to be expanded in a future iteration)
  d1 <- data.subset[(index1 || index2), ]

  # Return all class indices for downstream use
  return(list(index1, index2, index3, index4, index5, index6, index7))
}
