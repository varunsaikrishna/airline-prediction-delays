# ========================================================================================
# resample – balance the training set using SMOTE
# Author: Varun
#
# Description:
#   Applies the Synthetic Minority Over-sampling Technique (SMOTE) to the training data
#   frame to address class imbalance in the binary ARR_DEL15 response.
#   perc.over = 100 doubles the minority class; perc.under = 200 down-samples the
#   majority class to twice the synthetic minority count.
#
# Input:
#   data – training data frame containing ARR_DEL15 as the response column
#
# Output:
#   Resampled data frame with a more balanced class distribution.
# ========================================================================================
resample <- function(data) {
  resampled.data <- SMOTE(ARR_DEL15 ~ ., data, perc.over = 100, perc.under = 200)
  return(resampled.data)
}

# Usage example (disabled):
# prop.table(table(traindf$ARR_DEL15))
# table(traindf$ARR_DEL15)
# library(DMwR)
# traindf.resampled <- resample(traindf)
# prop.table(table(traindf.resampled$ARR_DEL15))
# table(traindf.resampled$ARR_DEL15)
