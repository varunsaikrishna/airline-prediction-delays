# ========================================================================================
# trainModel – template function for training a classification model
# Author: Varun
#
# Description:
#   Provides a structured scaffolding for training multiple classification models using
#   caret with 10-fold cross-validation.  The best model is selected and returned.
#   Currently implements logistic regression as a baseline; additional model slots are
#   provided as placeholders for extension.
#
# Input:
#   data – engineered training data frame with DELAY_GROUPS as the response column
#
# Output:
#   The best-performing fitted caret model object.
# ========================================================================================
trainModel <- function(data) {

  # Custom summary function: Accuracy, Sensitivity, Specificity
  stats <- function(data, lev = NULL, model = NULL) {
    c(
      postResample(data[, "pred"], data[, "obs"]),
      Sens = sensitivity(data[, "pred"], data[, "obs"]),
      Spec = specificity(data[, "pred"], data[, "obs"])
    )
  }

  # 10-fold cross-validation control
  control <- trainControl(
    method          = "cv",
    number          = 10,
    summaryFunction = stats,
    classProbs      = TRUE
  )

  metric <- ""  # set to "Accuracy", "Sens", or "Spec" as required

  # Model 1 – Logistic Regression (baseline) ==========================================
  set.seed(7)
  fit.logit <- train(
    DELAY_GROUPS ~ .,
    data       = data,
    method     = "glm",
    family     = "multinomial",
    metric     = metric,
    trControl  = control
  )

  # Model 2 – placeholder (add a second model here) ===================================
  set.seed(7)
  # fit.model2 <- train(...)

  # Model 3 – placeholder (add a third model here) ====================================
  set.seed(7)
  # fit.model3 <- train(...)

  # Model 4 – placeholder (add a fourth model here) ===================================
  set.seed(7)
  # fit.model4 <- train(...)

  # Select and return the best model ===================================================
  best.model <- fit.logit   # update this assignment after comparing model results
  return(best.model)
}
