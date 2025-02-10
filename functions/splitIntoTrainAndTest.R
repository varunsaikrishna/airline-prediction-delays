# ========================================================================================
# splitIntoTrainAndTest – stratified random split into training and test sets
# Author: Varun
#
# Description:
#   Uses caret::createDataPartition to perform a stratified split of the input data
#   frame, preserving the class distribution of ARR_DEL15 across both partitions.
#   By default, 70% of rows go to training and 30% go to test.
#
# Inputs:
#   dataset         – data frame to split; must contain an ARR_DEL15 column
#   fractionToTrain – proportion of rows allocated to the training set (default 0.7)
#
# Output:
#   Named list with two elements:
#     $train – training data frame
#     $test  – test data frame
#
# Example:
#   split.list <- splitIntoTrainAndTest(data, fractionToTrain = 0.8)
#   traindf    <- split.list[["train"]]
#   testdf     <- split.list[["test"]]
# ========================================================================================
splitIntoTrainAndTest <- function(dataset, fractionToTrain = 0.7) {
  set.seed(7)

  # createDataPartition returns row indices for the training set
  train.index <- createDataPartition(dataset$ARR_DEL15, p = fractionToTrain, list = FALSE)

  traindf <- dataset[ train.index, ]   # rows selected for training
  testdf  <- dataset[-train.index, ]   # remaining rows used for testing

  dataListTrainTest <- list(train = traindf, test = testdf)
  return(dataListTrainTest)
}

# Self-test (disabled – uncomment to verify the function behaviour):
# test.df <- data.frame(
#   Col1 = c(1,2,3,4,5,6,7,8,9,10),
#   Col2 = c(10,20,30,40,50,60,70,80,90,100)
# )
# test.list    <- splitIntoTrainAndTest(test.df)
# test.traindf <- test.list[["train"]]
# test.testdf  <- test.list[["test"]]
