# ========================================================================================
# Master script to orchestrate all helper scripts for airline delay prediction
# Author: Varun
# ========================================================================================

# Options ================================================================================
trainingSizeSmall <- TRUE

# 1.0 Load libraries and functions =======================================================
source("scripts/loadLibraries.R")
source("functions/trainModel.R")
source("functions/lookupAirportData.R")
source("functions/preprocess.R")
source("functions/clean.R")
source("functions/engineerFeatures.R")
source("functions/splitIntoTrainAndTest.R")
source("functions/analyzeCausesOfDelay.R")
source("functions/UnivariateAnalysis.R")
source("functions/multivariateAnalysis.R")
source("functions/predictDelays.R")
source("functions/max_num_flights.R")
source("functions/displayDelayProbabilities.R")
source("functions/appendAirportData.R")
source("functions/resample.R")
source("functions/resampleCustom.R")
source("functions/toMinutesAfterMidnight.R")
source("functions/numFlightsIn2017FromAirport.R")

# 2.0 Import and preprocess data =========================================================

# Load flight data from RData files and select the appropriate raw dataset
if (trainingSizeSmall) {
  load("data/Flight_Data_2017_Sampled.RData")
  set.seed(7)
  raw.data <- data_2017_100000
  numTrain <- 7000
  numTest  <- 3000
} else {
  load("data/Flight_Data_2017.RData")
  set.seed(7)
  raw.data <- sample_n(data_2017, 300000)
  numTrain <- 70000
  numTest  <- 30000
}

# Preprocess: set data types, append lat/long, and create response-class bins
preprocessed.data <- preprocess(raw.data)

# Remove rows that contain missing values we cannot impute
clean.data <- clean(preprocessed.data)

# Select features (without one-hot encoding) and partition into train/test sets
data          <- engineerFeatures(clean.data, ohe = FALSE)
data.list     <- splitIntoTrainAndTest(data, fractionToTrain = 0.89)
traindf       <- data.list[["train"]]
traindf       <- resampleCustom(traindf, numTrain)
testdf        <- data.list[["test"]]
testdf        <- sample_n(testdf, numTest)

# Select features with one-hot encoding and partition into train/test sets
ohe.data      <- engineerFeatures(clean.data, ohe = TRUE)
ohe.data.list <- splitIntoTrainAndTest(ohe.data, fractionToTrain = 0.89)
ohe.traindf   <- ohe.data.list[["train"]]
ohe.traindf   <- resampleCustom(ohe.traindf, numTrain)
ohe.testdf    <- ohe.data.list[["test"]]
ohe.testdf    <- sample_n(ohe.testdf, numTest)

# 3.0 Analyze data =======================================================================
# Run scripts/mainForAnalysis.R to perform exploratory data analysis

# 4.0 Train models =======================================================================

# Configure 5-fold cross-validation with balanced accuracy as the optimisation metric
control <- trainControl(
  method          = "cv",
  number          = 5,
  savePredictions = TRUE,
  verboseIter     = TRUE,
  returnData      = FALSE,
  returnResamp    = "all",       # retain losses across all model iterations
  classProbs      = TRUE,        # required to compute AUC
  summaryFunction = multiClassSummary,
  allowParallel   = TRUE
)
# -> trainControl specifies the resampling strategy; here 5-fold cross-validation is used.

metric <- "Balanced_Accuracy"

# Parallel Processing
# -> caret leverages the parallel package for multi-core training.
# -> allowParallel instructs caret to use the registered cluster below.
library(parallel)
nCores   <- detectCores(logical = FALSE)
nThreads <- detectCores(logical = TRUE)
cat("CPU with", nCores, "cores and", nThreads, "threads detected.\n")

library(doParallel)
cl <- makeCluster(nCores - 1)
registerDoParallel(cl)
# <-- Insert training code in this block
stopCluster(cl)
registerDoSEQ()

# 4.1 CART (Classification and Regression Trees) ========================================
set.seed(7)
system.time(fit.cart <- caret::train(ARR_DEL15 ~ ., data = traindf, method = "rpart",
                                     parms  = list(split = "information"),
                                     metric = metric, trControl = control, tuneLength = 10))
set.seed(7)
system.time(fit.cart2 <- caret::train(ARR_DEL15 ~ ., data = traindf, method = "rpart",
                                      parms  = list(split = "gini"),
                                      metric = "F1", trControl = control, tuneLength = 10))
# -> Final cp = 0.0002822467  |  Runtime: 155.74 s

set.seed(7)
system.time(fit.cart1 <- caret::train(ARR_DEL15 ~ ., data = traindf, method = "rpart",
                                      parms  = list(split = "gini"),
                                      metric = metric, trControl = control, tuneLength = 10))
# -> Final cp = 0.001809524  |  Runtime: 40.34 s

# Evaluate CART on test set
predictions.cart  <- predict(fit.cart,  testdf)
caret::confusionMatrix(predictions.cart,  testdf$ARR_DEL15)
predictions.cart1 <- predict(fit.cart1, testdf)
caret::confusionMatrix(predictions.cart1, testdf$ARR_DEL15)

# Class probabilities for ROC plot
predictions.cart1.probs <- predict(fit.cart1, newdata = testdf, type = "prob")$no_delay

# Persist models to disk
save(fit.cart,  file = "models/fit.cart_data_2017_resampled_balancedacc.RData")
save(fit.cart1, file = "models/fit.cart1_data_2017_resampled_balancedacc.RData")

# 4.2 Logistic Regression ===============================================================
set.seed(7)
system.time(fit.logit <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "glm",
                                      family = "binomial",
                                      metric = metric, trControl = control))
# -> Runtime: 385.14 s

set.seed(7)
system.time(fit.logitreg <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "regLogistic",
                                         family = "binomial",
                                         metric = metric, trControl = control))
# -> Final: cost = 2, loss = L1, epsilon = 0.001  |  Runtime: 339.44 s

set.seed(7)
system.time(fit.logitreg1 <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "regLogistic",
                                          family = "binomial",
                                          metric = metric, trControl = control, tuneLength = 5))
# -> Final: cost = 0.25, loss = L1, epsilon = 1  |  Runtime: 316.69 s

set.seed(7)
system.time(fit.logitreg2 <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "regLogistic",
                                          family = "binomial",
                                          metric = metric, trControl = control,
                                          tuneGrid = data.frame(.cost = 0.25, .loss = "L1", .epsilon = 1)))
# -> Final: cost = 0.25, loss = L2_primal, epsilon = 1e-04  |  Runtime: 9.72 s

# Evaluate logistic models on test set
predictions.logit     <- predict(fit.logit,     ohe.testdf)
caret::confusionMatrix(predictions.logit,     ohe.testdf$ARR_DEL15)
predictions.logitreg  <- predict(fit.logitreg,  ohe.testdf)
caret::confusionMatrix(predictions.logitreg,  ohe.testdf$ARR_DEL15)
predictions.logitreg1 <- predict(fit.logitreg1, ohe.testdf)
caret::confusionMatrix(predictions.logitreg1, ohe.testdf$ARR_DEL15)

# Class probabilities for ROC plot
predictions.logit.probs     <- predict(fit.logit,     ohe.testdf, type = "prob")$no_delay
predictions.logitreg1.probs <- predict(fit.logitreg1, ohe.testdf, type = "prob")$no_delay

# Persist models to disk
save(fit.logit,     file = "models/fit.logit_data_2017_resampled_balancedacc.RData")
save(fit.logitreg,  file = "models/fit.logitreg_data_2017_resampled_balancedacc.RData")
save(fit.logitreg1, file = "models/fit.logitreg1_data_2017_resampled_balancedacc.RData")
save(fit.logitreg2, file = "models/fit.logitreg2_data_2017_resampled_balancedacc.RData")

# 4.3 C5.0 Decision Tree ================================================================
grid.c50 <- expand.grid(.winnow = c(TRUE, FALSE), .trials = c(5, 6), .model = "tree")

system.time(fit.C5.0 <- caret::train(ARR_DEL15 ~ ., data = traindf,
                                     method = "C5.0", tuneGrid = grid.c50,
                                     metric = metric, trControl = control))
# -> Final: trials = 10, model = tree, winnow = FALSE  |  Runtime: 244.55 s

set.seed(7)
system.time(fit.C5.01 <- caret::train(ARR_DEL15 ~ ., data = traindf, tuneGrid = grid.c50,
                                      method = "C5.0", metric = metric, trControl = control))
# -> Final: trials = 8, model = tree, winnow = FALSE  |  Runtime: 136.87 s

# Evaluate C5.0 on test set
predictions.c50  <- predict(fit.C5.0,  testdf)
caret::confusionMatrix(predictions.c50,  testdf$ARR_DEL15)
predictions.c501 <- predict(fit.C5.01, testdf)
caret::confusionMatrix(predictions.c501, testdf$ARR_DEL15)

# Class probabilities for ROC plot
predictions.c501.probs <- predict(fit.C5.01, testdf, type = "prob")$no_delay

# Persist C5.0 model (tuning iterated: 1/10/20 trials, then 6/8/10/12, then 5/6)
save(fit.C5.01, file = "models/fit.C5.01_data_2017_resampled_balancedacc.RData")

# 4.4 GBM (Stochastic Gradient Boosting) ================================================
set.seed(7)
system.time(fit.gbm <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "gbm",
                                    metric = metric, trControl = control))
# -> Final: n.trees = 150, interaction.depth = 3, shrinkage = 0.1, n.minobsinnode = 10

set.seed(7)
system.time(fit.gbm1 <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "gbm",
                                     metric = metric, trControl = control,
                                     tuneGrid = data.frame(.n.trees = 150, .interaction.depth = 3,
                                                           .shrinkage = 0.1, .n.minobsinnode = 10)))
set.seed(7)
system.time(fit.gbm.300k <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "gbm",
                                         metric = metric, trControl = control,
                                         tuneGrid = data.frame(.n.trees = 150, .interaction.depth = 3,
                                                               .shrinkage = 0.1, .n.minobsinnode = 10)))

# Evaluate GBM on test set
predictions.gbm  <- predict(fit.gbm,  ohe.testdf)
caret::confusionMatrix(predictions.gbm,  ohe.testdf$ARR_DEL15)
predictions.gbm1 <- predict(fit.gbm1, ohe.testdf)
caret::confusionMatrix(predictions.gbm1, ohe.testdf$ARR_DEL15)

# Class probabilities for ROC plot
predictions.gbm.probs  <- predict(fit.gbm,  ohe.testdf, type = "prob")$no_delay
predictions.gbm1.probs <- predict(fit.gbm1, ohe.testdf, type = "prob")$no_delay

# Persist models to disk
save(fit.gbm,      file = "models/fit.gbm_data_2017_resampled_balancedacc.RData")
save(fit.gbm1,     file = "models/fit.gbm1_data_2017_resampled_balancedacc.RData")
save(fit.gbm.300k, file = "models/fit.gbm.300k_data_2017_resampled_balancedacc.RData")

# 4.5 eXtreme Gradient Boosting (XGBoost) ===============================================
xgbgrid <- expand.grid(
  nrounds          = 250,
  eta              = 0.2,
  max_depth        = 2,
  gamma            = 0.5,
  colsample_bytree = 0.8,
  min_child_weight = 1,
  subsample        = 1
)

set.seed(7)
system.time(fit.xgb <- caret::train(ARR_DEL15 ~ ., data = traindf, method = "xgbTree",
                                    metric = metric, trControl = control))
# -> Final: nrounds = 100, max_depth = 2, eta = 0.3  |  Runtime: 1234.50 s

set.seed(7)
system.time(fit.xgb1 <- caret::train(ARR_DEL15 ~ ., data = traindf, method = "xgbTree",
                                     metric = metric, trControl = control, tuneLength = 5))
# -> Final: nrounds = 250, max_depth = 5, eta = 0.4  |  Runtime: 2057.39 s

set.seed(7)
system.time(fit.xgb2 <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, trControl = control,
                                     tuneGrid = xgbgrid, metric = metric, method = "xgbTree",
                                     verbose = 1, num_class = 2))
set.seed(7)
system.time(fit.xgb3 <- caret::train(ARR_DEL15 ~ ., data = traindf, method = "xgbTree",
                                     metric = metric, trControl = control, tuneLength = 10))
# -> Runtime: 27270.56 s

set.seed(7)
system.time(fit.xgb4 <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "xgbTree",
                                     metric = metric, trControl = control, tuneGrid = xgbgrid))
set.seed(7)
system.time(fit.xgb.300k <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "xgbTree",
                                         metric = metric, trControl = control, tuneGrid = xgbgrid))

fit.xgb1$bestTune
plot(fit.xgb1)

# Evaluate XGBoost on test set
predictions.xgb      <- predict(fit.xgb,      testdf)
caret::confusionMatrix(predictions.xgb,      testdf$ARR_DEL15)
predictions.xgb1     <- predict(fit.xgb1,     testdf)
caret::confusionMatrix(predictions.xgb1,     testdf$ARR_DEL15)
predictions.xgb2     <- predict(fit.xgb2,     testdf)
caret::confusionMatrix(predictions.xgb2,     testdf$ARR_DEL15)
predictions.xgb3     <- predict(fit.xgb3,     testdf)
caret::confusionMatrix(predictions.xgb3,     testdf$ARR_DEL15)
predictions.xgb4     <- predict(fit.xgb4,     ohe.testdf)
caret::confusionMatrix(predictions.xgb4,     ohe.testdf$ARR_DEL15)
predictions.xgb.300k <- predict(fit.xgb.300k, ohe.testdf)
caret::confusionMatrix(predictions.xgb.300k, ohe.testdf$ARR_DEL15)
roc(ohe.testdf$ARR_DEL15, predictions.xgb.300k.probs)

# Class probabilities for ROC plot
predictions.xgb1.probs     <- predict(fit.xgb1,     testdf,     type = "prob")$no_delay
predictions.xgb2.probs     <- predict(fit.xgb2,     testdf,     type = "prob")$no_delay
predictions.xgb4.probs     <- predict(fit.xgb4,     ohe.testdf, type = "prob")$no_delay
predictions.xgb.300k.probs <- predict(fit.xgb.300k, ohe.testdf, type = "prob")$no_delay

# Persist models to disk
save(fit.xgb2,     file = "models/fit.xgb2_data_2017_resampled_balancedacc.RData")
save(fit.xgb1,     file = "models/fit.xgb1_data_2017_resampled_balancedacc.RData")
save(fit.xgb4,     file = "models/fit.xgb4_data_2017_resampled_balancedacc.RData")
save(fit.xgb.300k, file = "models/fit.xgb.300k_data_2017_resampled_balancedacc.RData")

# 4.6 Additional Models (Neural Net and LogitBoost) =====================================
nnetGrid <- expand.grid(size  = seq(from = 5, to = 10, by = 1),
                        decay = seq(from = 0.02, to = 0.1, by = 0.02))

set.seed(7)
system.time(fit.nnet <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "nnet",
                                     tuneLength = 5, metric = metric, trControl = control))
# -> Final: size = 1, decay = 0.1  |  Runtime: 49.63 s

set.seed(7)
system.time(fit.nnet1 <- caret::train(ARR_DEL15 ~ ., data = ohe.traindf, method = "nnet",
                                      tuneGrid = nnetGrid, metric = metric, trControl = control))
# -> Runtime: 221.36 s

predictions.nnet  <- predict(fit.nnet,  ohe.testdf)
caret::confusionMatrix(predictions.nnet,  ohe.testdf$ARR_DEL15)
predictions.nnet1 <- predict(fit.nnet1, ohe.testdf)
caret::confusionMatrix(predictions.nnet1, ohe.testdf$ARR_DEL15)
predictions.nnet.probs <- predict(fit.nnet, ohe.testdf, type = "prob")
save(fit.nnet, file = "models/fit.nnet_data_2017_resampled_balancedacc.RData")

set.seed(7)
system.time(fit.LogitBoost <- caret::train(ARR_DEL15 ~ ., data = traindf, method = "LogitBoost",
                                           metric = metric, trControl = control))
# -> Final: nIter = 21  |  Runtime: 71.64 s

tunegridlogitboost <- expand.grid(nIter = seq(12, 31, 1))
set.seed(7)
system.time(fit.LogitBoost1 <- caret::train(ARR_DEL15 ~ ., data = traindf, method = "LogitBoost",
                                            tuneGrid = tunegridlogitboost,
                                            metric = metric, trControl = control))
# -> Final: nIter = 15  |  Runtime: 20.08 s

predictions.logitboost  <- predict(fit.LogitBoost,  testdf)
caret::confusionMatrix(predictions.logitboost,  testdf$ARR_DEL15)
predictions.logitboost1 <- predict(fit.LogitBoost1, testdf)
caret::confusionMatrix(predictions.logitboost1, testdf$ARR_DEL15)
predictions.logitboost.probs <- predict(fit.LogitBoost, testdf, type = "prob")$no_delay

save(fit.LogitBoost,  file = "models/fit.logitboost_data_2017_resampled_balancedacc.RData")
save(fit.LogitBoost1, file = "models/fit.logitboost1_data_2017_resampled_balancedacc.RData")

# Random Forest
set.seed(7)
system.time(fit.rf <- caret::train(ARR_DEL15 ~ ., data = traindf, method = "rf",
                                   metric = metric, trControl = control))
# -> Runtime: 17110.96 s
save(fit.rf, file = "models/fit.rf_data_2017_10000_balancedacc.RData")

# 5.0 Compare Models =====================================================================
results <- resamples(list(
  CART    = fit.cart1,
  LR      = fit.logit,
  LR.reg  = fit.logitreg1,
  C50     = fit.C5.01,
  XGBoost = fit.xgb4,
  GBM     = fit.gbm
))

summary(results)
dotplot(results)
dotplot(results, metric = "Accuracy")
dotplot(results, metric = metric, main = "Cross-Validated Balanced Accuracy")

# 6.0 Model Stacking (Ensembling) ========================================================
# -> Combine predictions of multiple caret models (caretEnsemble approach).
# -> Before stacking, check inter-model correlations. Stacking is most beneficial
#    when pairwise prediction correlation is below 0.75.
# -> References:
#    https://cran.r-project.org/web/packages/caretEnsemble/vignettes/caretEnsemble-intro.html
#    https://www.analyticsvidhya.com/blog/2017/02/introduction-to-ensembling-along-with-implementation-in-r/
modelCor(results)

# 6.1 Stacking on 300k instance subset ==================================================
trainControl <- trainControl(
  method          = "repeatedcv",
  number          = 4,
  repeats         = 2,
  savePredictions = TRUE,
  verboseIter     = TRUE,
  returnData      = FALSE,
  returnResamp    = "all",
  classProbs      = TRUE,
  summaryFunction = multiClassSummary,
  allowParallel   = TRUE
)

# Out-of-fold training predictions for the meta-learner input features
ohe.traindf$OOF_pred_gbm_300 <- fit.gbm.300k$pred$no_delay[order(fit.gbm.300k$pred$no_delay)]
ohe.traindf$OOF_pred_xgb_300 <- fit.xgb.300k$pred$no_delay[order(fit.xgb.300k$pred$no_delay)]

# Base-model predictions on the test set
ohe.testdf$OOF_pred_gbm_300 <- predict(fit.gbm.300k, ohe.testdf, type = "prob")$no_delay
ohe.testdf$OOF_pred_xgb_300 <- predict(fit.xgb.300k, ohe.testdf, type = "prob")$no_delay

predictors_top_300 <- c("OOF_pred_xgb_300", "OOF_pred_gbm_300")

set.seed(7)
fit.stackreglogit <- caret::train(ohe.traindf[, predictors_top_300], ohe.traindf$ARR_DEL15,
                                  method = "regLogistic", trControl = trainControl, tuneLength = 5)

ohe.testdf$reglogit_stacked <- predict(fit.stackreglogit, ohe.testdf[, predictors_top_300])
caret::confusionMatrix(ohe.testdf$reglogit_stacked, ohe.testdf$ARR_DEL15)

stackreglogit.prob <- predict(fit.stackreglogit, ohe.testdf[, predictors_top_300], type = "prob")$no_delay
roc(ohe.testdf$ARR_DEL15, stackreglogit.prob)
save(fit.stackreglogit, file = "models/fit.stackreglogit.300k_data_2017_resampled_balancedacc.RData")

# 6.2 Stacking on 10k instance subset ===================================================
ohe.traindf$OOF_pred_gbm      <- fit.gbm1$pred$no_delay[order(fit.gbm1$pred$no_delay)]
ohe.traindf$OOF_pred_xgb      <- fit.xgb4$pred$no_delay[order(fit.xgb4$pred$no_delay)]
ohe.traindf$OOF_pred_reglogit <- fit.logitreg2$pred$no_delay[order(fit.logitreg2$pred$no_delay)]

ohe.testdf$OOF_pred_gbm      <- predict(fit.gbm1,      ohe.testdf, type = "prob")$no_delay
ohe.testdf$OOF_pred_xgb      <- predict(fit.xgb4,      ohe.testdf, type = "prob")$no_delay
ohe.testdf$OOF_pred_reglogit <- predict(fit.logitreg2,  ohe.testdf, type = "prob")$no_delay

predictors_top <- c("OOF_pred_xgb", "OOF_pred_gbm")

set.seed(7)
fit.stacklogit <- caret::train(ohe.traindf[, predictors_top], ohe.traindf$ARR_DEL15,
                               method = "glm", trControl = trainControl)
set.seed(7)
fit.stackcart <- caret::train(ohe.traindf[, predictors_top], ohe.traindf$ARR_DEL15,
                              method = "rpart", trControl = trainControl, tuneLength = 10)
set.seed(7)
fit.stackgbm <- caret::train(ohe.traindf[, predictors_top], ohe.traindf$ARR_DEL15,
                             method = "gbm", trControl = trainControl, tuneLength = 5)
set.seed(7)
fit.stackreglogit <- caret::train(ohe.traindf[, predictors_top], ohe.traindf$ARR_DEL15,
                                  method = "regLogistic", trControl = trainControl, tuneLength = 5)

ohe.testdf$glm_stacked      <- predict(fit.stacklogit,    ohe.testdf[, predictors_top])
caret::confusionMatrix(ohe.testdf$glm_stacked,      ohe.testdf$ARR_DEL15)
ohe.testdf$cart_stacked     <- predict(fit.stackcart,     ohe.testdf[, predictors_top])
caret::confusionMatrix(ohe.testdf$cart_stacked,     ohe.testdf$ARR_DEL15)
ohe.testdf$gbm_stacked      <- predict(fit.stackgbm,      ohe.testdf[, predictors_top])
caret::confusionMatrix(ohe.testdf$gbm_stacked,      ohe.testdf$ARR_DEL15)
ohe.testdf$reglogit_stacked <- predict(fit.stackreglogit, ohe.testdf[, predictors_top])
caret::confusionMatrix(ohe.testdf$reglogit_stacked, ohe.testdf$ARR_DEL15)

glm_stacked.prob   <- predict(fit.stacklogit,    ohe.testdf[, predictors_top], type = "prob")$no_delay
stackreglogit.prob <- predict(fit.stackreglogit, ohe.testdf[, predictors_top], type = "prob")$no_delay
gbm_stacked.prob   <- predict(fit.stackgbm,      ohe.testdf[, predictors_top], type = "prob")$no_delay

save(fit.stacklogit,   file = "models/fit.stacklogit_data_2017_resampled_balancedacc.RData")
save(fit.stackreglogit, file = "models/fit.stackreglogit_data_2017_resampled_balancedacc.RData")

# Distribution of predictions plot ======================================================
dframe <- data.frame(chd = as.factor(ohe.testdf$ARR_DEL15), prediction = predictions.xgb1.probs)

ggplot(ohe.testdf, aes(x = predictions.xgb1.probs, fill = ARR_DEL15)) +
  geom_histogram(position = "identity", binwidth = 0.05, alpha = 0.5)
hist(predictions.xgb1.probs)
ggplot(dframe, aes(x = predictions.xgb1.probs$no_delay, fill = chd)) +
  geom_histogram(binwidth = 0.05, alpha = 0.5, position = "identity")

# 7.0 Variable Importance ===============================================================
plot(varImp(fit.xgb4), top = 20)
plot(varImp(fit.gbm1), top = 20)

# 8.0 ROC Curve Comparison ==============================================================
library(randomcoloR)
library(pROC)
library(ROCR)
colors <- randomColor(count = 10, hue = "random", luminosity = "dark")

roc1 <- roc(testdf$ARR_DEL15,       predictions.cart1.probs,     col = colors[1], percent = TRUE, asp = NA,
            plot = TRUE, print.auc = TRUE, grid = TRUE, main = "ROC comparison",
            print.auc.x = 103, print.auc.y = 100)
roc2 <- roc(testdf$ARR_DEL15,       predictions.logit.probs,     plot = TRUE, add = TRUE,
            percent = roc1$percent, col = colors[2], print.auc = TRUE,
            print.auc.x = 103, print.auc.y = 90)
roc3 <- roc(ohe.testdf$ARR_DEL15,   predictions.logitreg1.probs, plot = TRUE, add = TRUE,
            percent = roc1$percent, col = colors[3], print.auc = TRUE,
            print.auc.x = 103, print.auc.y = 80)
roc4 <- roc(ohe.testdf$ARR_DEL15,   predictions.c501.probs,      plot = TRUE, add = TRUE,
            percent = roc1$percent, col = colors[4], print.auc = TRUE,
            print.auc.x = 103, print.auc.y = 70)
roc5 <- roc(testdf$ARR_DEL15,       predictions.gbm.probs,       plot = TRUE, add = TRUE,
            percent = roc1$percent, col = colors[5], print.auc = TRUE,
            print.auc.x = 103, print.auc.y = 60)
roc6 <- roc(testdf$ARR_DEL15,       predictions.xgb4.probs,      plot = TRUE, add = TRUE,
            percent = roc1$percent, col = colors[6], print.auc = TRUE,
            print.auc.x = 103, print.auc.y = 50)
roc7 <- roc(ohe.testdf$ARR_DEL15,   fit.stackreglogit,           plot = TRUE, add = TRUE,
            percent = roc1$percent, col = colors[7], print.auc = TRUE,
            print.auc.x = 103, print.auc.y = 40)
roc8 <- roc(ohe.testdf$ARR_DEL15,   fit.stacklogit,              plot = TRUE, add = TRUE,
            percent = roc1$percent, col = colors[8], print.auc = TRUE,
            print.auc.x = 103, print.auc.y = 30)
legend("bottomright",
       legend = c("CART", "Logistic Regression", "Regularised Logistic Reg",
                  "C5.0", "GBM", "XGBoost", "Stack (Logistic)", "Stack (Reg Logistic)"),
       col = colors[1:8], lwd = 2)

# 9.0 Apply Model to a New Flight =======================================================
load("models/fit.xgb_data_2017_10000.test.RData")

# Example prediction: New York JFK (12478) to Atlanta ATL (10397), Saturday April 7
predictions <- predictDelays(
  model             = fit.xgb,
  month             = 4,
  day_of_month      = 7,
  day_of_week       = "Saturday",
  carrier           = "American",
  origin_airport_id = 12478,   # New York JFK
  dest_airport_id   = 10397,   # Atlanta ATL
  departure_time    = 800,
  arrival_time      = 955,
  flight_duration   = 115,
  distance          = 746      # https://www.distance.to/Atlanta/New-York
)
displayDelayProbabilities(predictions)
