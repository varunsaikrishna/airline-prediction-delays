# ========================================================================================
# resampleCustom – balanced random subsampling without replacement
# Author: Varun
#
# Description:
#   Draws an equal number of rows from the delayed and non-delayed classes, producing
#   a perfectly balanced dataset of the requested total size.  Sampling is done without
#   replacement, so numberOfSamples must not exceed twice the size of the smaller class.
#
# Inputs:
#   data            – data frame containing ARR_DEL15 as the response column
#   numberOfSamples – total number of rows to return (split evenly between classes)
#
# Output:
#   Balanced data frame with numberOfSamples rows.
# ========================================================================================
resampleCustom <- function(data, numberOfSamples) {
  subsetTrue  <- data[data$ARR_DEL15 == "delay", ]
  subsetFalse <- data[data$ARR_DEL15 != "delay", ]

  # Reset row names to avoid index collisions after subsetting
  rownames(subsetTrue)  <- seq_len(nrow(subsetTrue))
  rownames(subsetFalse) <- seq_len(nrow(subsetFalse))

  numTrue  <- nrow(subsetTrue)
  numFalse <- nrow(subsetFalse)

  # Validate that the requested sample size is achievable from both classes
  if (numberOfSamples / 2 > numTrue || numberOfSamples / 2 > numFalse) {
    cat("Error: numberOfSamples too large for the available data in resampleCustom.\n")
    return(NULL)
  }

  # Draw equal-sized random samples from each class
  indexTrueSelected  <- sample(seq_len(numTrue),  numberOfSamples / 2, replace = FALSE)
  indexFalseSelected <- sample(seq_len(numFalse), numberOfSamples / 2, replace = FALSE)

  subsetTrue  <- subsetTrue[indexTrueSelected,  ]
  subsetFalse <- subsetFalse[indexFalseSelected, ]

  resampledData <- rbind(subsetTrue, subsetFalse)
  return(resampledData)
}

# Usage example (disabled):
# table(data$ARR_DEL15)
# prop.table(table(data$ARR_DEL15))
# resampled.data <- resampleCustom(ohe.traindf, 20000)
# table(resampled.data$ARR_DEL15)
# prop.table(table(resampled.data$ARR_DEL15))
