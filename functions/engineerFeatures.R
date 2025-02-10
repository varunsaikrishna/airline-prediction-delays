# ========================================================================================
# Feature Engineering Function
# Author: Varun
# Inputs:
#   data : data frame with preprocessed flight records
#   ohe  : logical; if TRUE apply one-hot encoding to categorical columns
# Output:
#   Data frame containing only the selected features, optionally one-hot encoded.
# ========================================================================================
engineerFeatures <- function(data, ohe) {

  # Feature selection
  # -> Only the features listed below are retained for modelling.
  # -> Commented-out features were explored but ultimately excluded from the final model.
  included.features <- c(
    "ARR_DEL15",
    "MONTH",
    "DAY_OF_MONTH",
    "DAY_OF_WEEK",
    "CARRIER",
    "ORIGIN_AIRPORT_ID",
    "DEST_AIRPORT_ID",
    "DEP_TIME_BINS",
    "ARR_TIME_BINS",
    "DISTANCE",
    "ORIGIN_AIRPORT_STATE_NAME",
    "DEST_AIRPORT_STATE_NAME",
    "CRS_DEP_TIME_MINS",
    "CRS_ARR_TIME_MINS"
    # "CRS_DEP_TIME_MINS_SQUARED",
    # "CRS_ARR_TIME_MINS_SQUARED",
    # "ORIGIN_AIRPORT_SIZE",
    # "DEST_AIRPORT_SIZE"
  )

  dataset    <- data.frame(data)
  data.subset <- dataset[included.features]

  if (ohe == TRUE) {
    # One-Hot Encoding (OHE)
    # -> OHE binarises categorical features so that linear models and gradient boosters
    #    can leverage them directly.
    # -> Tree-based models (e.g. Random Forest) handle factors natively, so OHE is
    #    not strictly required for those, but is applied here for consistency.

    # Temporarily convert the response to numeric so OHE does not transform it
    data.subset$ARR_DEL15 <- as.numeric(data.subset$ARR_DEL15)

    # One-hot encode all factor columns
    dmy             <- dummyVars(" ~ .", data = data.subset)
    data.subset.ohe <- data.frame(predict(dmy, newdata = data.subset))

    # Restore the response as a factor with valid class names
    data.subset.ohe$ARR_DEL15 <- factor(data.subset.ohe$ARR_DEL15)
    levels(data.subset.ohe$ARR_DEL15) <- make.names(c("no_delay", "delay"))

    return(data.subset.ohe)

  } else {
    # No one-hot encoding: simply relabel factor levels to valid R names
    levels(data.subset$ARR_DEL15) <- make.names(c("no_delay", "delay"))
    return(data.subset)
  }
}
