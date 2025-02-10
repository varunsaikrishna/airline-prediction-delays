# ========================================================================================
# US Domestic Flight Delay Prediction – Full Exploratory and Modelling Script
# Author: Varun
#
# Dataset Description:
#   Airline on-time performance data from the US Bureau of Transportation Statistics
#   covering all 12 months of 2017 domestic flights.
#
#   Key feature descriptions:
#     ORIGIN_AIRPORT_ID  – DOT-assigned unique identifier for the origin airport
#     CRS_DEP_TIME       – Scheduled departure time (local, HHMM format)
#     CRS_ARR_TIME       – Scheduled arrival time  (local, HHMM format)
#     ARR_DELAY          – Arrival delay in minutes (negative = early)
#     CRS_ELAPSED_TIME   – Scheduled flight duration in minutes
#     FL_DATE            – Date of the flight (used for time-series analysis)
#     CARRIER_DELAY,
#     WEATHER_DELAY,
#     NAS_DELAY,
#     SECURITY_DELAY,
#     LATE_AIRCRAFT_DELAY – Breakdown of delay cause in minutes
#
# Comment convention:
#   "# ->"  personal notes / analytical reasoning
#   "#"     main objective of the code block
#
# Changelog:
#   v1 (19/03/2018) – Added delay-cause features; added FL_DATE parsing; added
#                     DELAY_GROUPS multiclass response; added lat/long plotting.
#   v4 (03/04/2018) – Revised feature engineering; added Airport_Lookup data;
#                     added model evaluation (8 algorithms) and model comparison;
#                     added delay prediction function scaffolding.
# ========================================================================================

# 1.0 Import Data ========================================================================
# Set working directory to project root (update path as needed)
# setwd("path/to/project")

load("data/Flight_Data_2017_Sampled.RData")
dataset   <- data_2017_100000
dataset$X <- NULL    # drop the auto-generated index column

# 1.1 Load required libraries ============================================================
load.libraries <- c(
  "dplyr", "Hmisc", "ggplot2", "ggmap", "igraph", "lattice", "OpenStreetMap",
  "GoodmanKruskal", "caret", "ROCR", "corrplot", "ggthemes", "tictoc",
  "MASS", "caTools", "xgboost", "Matrix", "MLmetrics", "doParallel",
  "bst", "RSNNS", "caretEnsemble", "timeDate", "gridExtra"
)
sapply(load.libraries, require, character = TRUE)

# Helper: install any packages not yet present, then load
ipak <- function(pkg) {
  new.pkg <- pkg[!(pkg %in% installed.packages()[, "Package"])]
  if (length(new.pkg)) install.packages(new.pkg, dependencies = TRUE)
  sapply(pkg, require, character.only = TRUE)
}
ipak(load.libraries)

# 1.2 Create the multiclass delay response variable ======================================
# Inspect the ARR_DELAY distribution before binning
hist(dataset$ARR_DELAY, 2000, xlim = c(-60, 120))
# -> Distribution is right-skewed; most delays fall between -60 and +120 minutes.
# -> 15-minute bins capture the practically relevant delay bands.

dataset$DELAY_GROUPS <- cut(
  dataset$ARR_DELAY,
  breaks = c(-Inf, 1, 16, 31, 46, 61, 121, Inf),
  labels = c(
    "no_delay",
    "delay.1.to.15.mins",
    "delay.16.to.30.mins",
    "delay.31.to.45.mins",
    "delay.46.to.60.mins",
    "delay.61.to.120.mins",
    "delay.121.mins.or.more"
  ),
  right = FALSE
)
# -> Values < 1 minute are treated as on-time; positive values are grouped in 15-min bands.
# -> DELAY_GROUPS becomes the primary 7-class response variable.

# 1.3 Preprocessing ======================================================================
# Parse flight date
dataset$FL_DATE <- as.Date(dataset$FL_DATE)

# Cast columns to appropriate types
dataset$ORIGIN_AIRPORT_ID <- factor(dataset$ORIGIN_AIRPORT_ID)
dataset$DEST_AIRPORT_ID   <- factor(dataset$DEST_AIRPORT_ID)
dataset$MONTH             <- factor(dataset$MONTH)
dataset$DAY_OF_MONTH      <- factor(dataset$DAY_OF_MONTH)
dataset$DAY_OF_WEEK       <- factor(dataset$DAY_OF_WEEK)

# Bin scheduled departure and arrival times into hourly intervals
timeBreaks <- c(1, 100, 200, 300, 400, 500, 600, 700, 800, 900,
                1000, 1100, 1200, 1300, 1400, 1500, 1600, 1700,
                1800, 1900, 2000, 2100, 2200, 2300)
timeLabels <- make.names(c(
  "0000.to.0100", "0100.to.0159", "0200.to.0259", "0300.to.0359",
  "0400.to.0459", "0500.to.0559", "0600.to.0659", "0700.to.0759",
  "0800.to.0859", "0900.to.0959", "1000.to.1059", "1100.to.1159",
  "1200.to.1259", "1300.to.1359", "1400.to.1459", "1500.to.1559",
  "1600.to.1659", "1700.to.1759", "1800.to.1859", "1900.to.1959",
  "2000.to.2059", "2100.to.2159", "2200.to.2259", "2300.to.2359"
))

dataset$DEP_TIME_BINS <- cut(dataset$CRS_DEP_TIME, breaks = timeBreaks, right = FALSE)
levels(dataset$DEP_TIME_BINS) <- timeLabels

dataset$ARR_TIME_BINS <- cut(dataset$CRS_ARR_TIME, breaks = timeBreaks, right = FALSE)
levels(dataset$ARR_TIME_BINS) <- timeLabels

# Append geographic coordinates (requires lookupAirportData functions)
ORIGIN_AIRPORT_LAT  <- as.numeric(lookupLatitude(dataset$ORIGIN_AIRPORT_ID))
ORIGIN_AIRPORT_LONG <- as.numeric(lookupLongitude(dataset$ORIGIN_AIRPORT_ID))
DEST_AIRPORT_LAT    <- as.numeric(lookupLatitude(dataset$DEST_AIRPORT_ID))
DEST_AIRPORT_LONG   <- as.numeric(lookupLongitude(dataset$DEST_AIRPORT_ID))
dataset <- cbind(dataset, ORIGIN_AIRPORT_LAT, ORIGIN_AIRPORT_LONG,
                 DEST_AIRPORT_LAT, DEST_AIRPORT_LONG)

# 1.4 Analyse causes of delay ============================================================
attach(dataset)
delayedFlightsWithKnownReason <- subset(
  dataset,
  CARRIER_DELAY       > 0 |
  NAS_DELAY           > 0 |
  WEATHER_DELAY       > 0 |
  SECURITY_DELAY      > 0 |
  LATE_AIRCRAFT_DELAY > 0
)

totalNumDelayedFlights             <- length(na.omit(DELAY_GROUPS[DELAY_GROUPS != "no delay"]))
numDelayedFlightsWithReason        <- length(na.omit(delayedFlightsWithKnownReason$DELAY_GROUPS))
numDelayedFlightsWithUnknownReason <- totalNumDelayedFlights - numDelayedFlightsWithReason

reason1 <- length(na.omit(CARRIER_DELAY[CARRIER_DELAY > 0]))
reason2 <- length(na.omit(NAS_DELAY[NAS_DELAY > 0]))
reason3 <- length(na.omit(WEATHER_DELAY[WEATHER_DELAY > 0]))
reason4 <- length(na.omit(SECURITY_DELAY[SECURITY_DELAY > 0]))
reason5 <- length(na.omit(LATE_AIRCRAFT_DELAY[LATE_AIRCRAFT_DELAY > 0]))

par(mai = c(1, 2, 0.5, 0.5))
barplot(
  c(numDelayedFlightsWithUnknownReason, reason1, reason2, reason3, reason4, reason5),
  horiz     = TRUE,
  las       = 1,
  main      = "Reasons for Flight Delays",
  xlab      = "Number of Delayed Flights",
  names.arg = c("Cause Unknown", "Carrier", "National Air System",
                "Weather", "Security", "Late Aircraft"),
  cex.names = 1.0
)

# Distribution histograms for each delay cause
par(mai = c(0.5, 0.5, 0.5, 0.5))
hist(na.omit(CARRIER_DELAY[CARRIER_DELAY > 0]),       breaks = 1000, xlim = c(-60, 240), main = "Carrier Delay")
hist(na.omit(NAS_DELAY[NAS_DELAY > 0]),               breaks = 1000, xlim = c(-10,  60), main = "NAS Delay")
hist(na.omit(WEATHER_DELAY[WEATHER_DELAY > 0]),       breaks = 1000, xlim = c(-60, 240), main = "Weather Delay")
hist(na.omit(SECURITY_DELAY[SECURITY_DELAY > 0]),     breaks = 1000, xlim = c(-60, 240), main = "Security Delay")
hist(na.omit(LATE_AIRCRAFT_DELAY[LATE_AIRCRAFT_DELAY > 0]), breaks = 1000, xlim = c(-60, 240), main = "Late Aircraft Delay")

# Categorical delay breakdowns
delayedFlights <- subset(dataset, ARR_DELAY > 0)
boxplot(delayedFlights$ARR_DELAY  ~ delayedFlights$DAY_OF_WEEK,
        data = delayedFlights, main = "Arrival Delay by Day of Week",
        xlab = "Day of Week", ylab = "Delay (minutes)", outline = FALSE)
boxplot(delayedFlights$CRS_DEP_TIME ~ delayedFlights$DELAY_GROUPS,
        data = delayedFlights, main = "Delay Group vs Departure Time",
        xlab = "Delay Group", ylab = "Departure Time", outline = FALSE)

# 1.5 Plot airport locations =============================================================
# -> Reference: https://rstudio-pubs-static.s3.amazonaws.com/254085_f70afc81201b40c8989091a3e6173dc1.html
bbox2 <- make_bbox(dataset$DEST_AIRPORT_LONG, dataset$DEST_AIRPORT_LAT, f = 0.00001)
map   <- openmap(c(bbox2[4], bbox2[1]), c(bbox2[2], bbox2[3]), type = "esri")
map   <- openproj(map)

p0 <- autoplot(map)
p  <- p0 + geom_point(aes(x = DEST_AIRPORT_LONG, y = DEST_AIRPORT_LAT),
                       data = dataset, alpha = 1, size = 0.5) +
  ggtitle("US Domestic Airports")
p1 <- p + geom_point(
  aes(x = DEST_AIRPORT_LONG, y = DEST_AIRPORT_LAT, size = ARR_DELAY),
  colour = I(alpha("black", 0.5)), data = dataset) +
  scale_size(name = "Arrival\nDelay",
             breaks = c(15, 30, 45, 60, 120),
             labels = c("<15 min", "15-30 min", "30-45 min", "45-60 min", ">120 min"),
             limits = c(0, 1000))
p1

# 1.9 Train / test split =================================================================
set.seed(7)
test.index          <- createDataPartition(dataset$DELAY_GROUPS, p = 0.7, list = FALSE)
testdf.unprocessed  <- dataset[-test.index, ]
traindf.unprocessed <- dataset[ test.index, ]

# 2.0 Exploratory analysis ===============================================================
head(traindf.unprocessed)
dim(traindf.unprocessed)    # 315 016 rows × 22 columns
str(traindf.unprocessed)
sapply(traindf.unprocessed, class)
describe(traindf.unprocessed)
# -> ARR_DELAY has ~10 372 missing values (~2.3% of rows).
# -> Delay-cause columns have ~352 318 missing values (only recorded when a delay occurred).

# 3.0 Visualise the training data ========================================================
plotHist <- function(data_in, i) {
  df <- data.frame(x = data_in[[i]])
  p  <- ggplot(data = df, aes(x = factor(x))) +
    stat_count() + xlab(colnames(data_in)[i]) + theme_light() +
    theme(axis.text.x = element_text(angle = 90, hjust = 1))
  return(p)
}

plotDen <- function(data_in, i) {
  df <- data.frame(x = data_in[[i]], delay_groups = data_in$DELAY_GROUPS)
  p  <- ggplot(data = df) +
    geom_line(aes(x = x), stat = "density", size = 1, alpha = 1.0) +
    xlab(paste0(colnames(data_in)[i], "\nSkewness: ",
                round(skewness(data_in[[i]], na.rm = TRUE), 2))) +
    theme_light()
  return(p)
}

doPlots <- function(data_in, fun, ii, ncol = 3) {
  pp <- list()
  for (i in ii) pp <- c(pp, list(fun(data_in = data_in, i = i)))
  do.call("grid.arrange", c(pp, ncol = ncol))
}

# Kernel density plots for numerical features
doPlots(traindf.unprocessed, fun = plotDen,  ii = 1:3,   ncol = 2)
doPlots(traindf.unprocessed, fun = plotDen,  ii = 8:12,  ncol = 2)
doPlots(traindf.unprocessed, fun = plotDen,  ii = 13:17, ncol = 2)
doPlots(traindf.unprocessed, fun = plotHist, ii = 8:9,   ncol = 1)

# Bar plots for categorical features
doPlots(traindf.unprocessed, fun = plotHist, ii = 5,  ncol = 1)
doPlots(traindf.unprocessed, fun = plotHist, ii = 20, ncol = 1)
# -> The response variable distribution is right-skewed; most flights are on-time.

# 4.0 Data Cleaning ======================================================================

# 4.1 Identify and handle missing values
colSums(sapply(dataset, is.na))
# -> ARR_DELAY: 10 372 missing rows (~2.3%) – safe to remove.

plot_Missing <- function(data_in, title = NULL) {
  temp_df   <- as.data.frame(ifelse(is.na(data_in), 0, 1))
  temp_df   <- temp_df[, order(colSums(temp_df))]
  data_temp <- expand.grid(list(x = 1:nrow(temp_df), y = colnames(temp_df)))
  data_temp$m <- as.vector(as.matrix(temp_df))
  data_temp <- data.frame(x = unlist(data_temp$x),
                          y = unlist(data_temp$y),
                          m = unlist(data_temp$m))
  ggplot(data_temp) +
    geom_tile(aes(x = x, y = y, fill = factor(m))) +
    scale_fill_manual(values = c("white", "black"),
                      name   = "Missing\n(0=Yes, 1=No)") +
    theme_light() + ylab("") + xlab("") + ggtitle(title)
}
plot_Missing(dataset[, colSums(is.na(dataset)) > 0], title = "Missing Values")

# 4.2 Remove rows with unresolvable missing values
dataset <- dataset %>%
  filter(!is.na(ARR_DELAY))     %>%
  filter(!is.na(DEP_TIME_BINS)) %>%
  filter(!is.na(ARR_TIME_BINS))
describe(dataset)

# 5.0 Feature Engineering ================================================================
# One-Hot Encoding (OHE)
# -> OHE binarises categorical features so that linear and gradient-boosting models
#    can use them directly.  Tree-based models handle factors natively; OHE is
#    applied here for consistency across all model families.

included.features <- c(
  "ARR_DELAY", "MONTH", "DAY_OF_MONTH", "DAY_OF_WEEK", "CARRIER",
  "ORIGIN_AIRPORT_ID", "DEST_AIRPORT_ID", "DEP_TIME_BINS", "ARR_TIME_BINS", "DISTANCE"
)
dataset <- dataset[included.features]

# OHE requires a numeric response; cast temporarily then restore
dataset$DELAY_GROUPS <- as.numeric(dataset$DELAY_GROUPS)
dmy          <- dummyVars(" ~ .", data = dataset)
dataset.ohe  <- data.frame(predict(dmy, newdata = dataset))

dataset$DELAY_GROUPS     <- factor(dataset$DELAY_GROUPS)
dataset.ohe$DELAY_GROUPS <- factor(dataset.ohe$DELAY_GROUPS)

# Apply valid R names to factor levels
delayLevels <- make.names(c(
  "no_delay", "delay.1.to.15.mins", "delay.16.to.30.mins", "delay.31.to.45.mins",
  "delay.46.to.60.mins", "delay.61.to.120.mins", "delay.121.mins.or.more"
))
levels(dataset$DELAY_GROUPS)     <- delayLevels
levels(dataset.ohe$DELAY_GROUPS) <- delayLevels

# 6.0 Train / test split =================================================================
# Subsample to 10% of data to speed up initial training iterations
cutoff     <- round(0.1 * nrow(dataset))
dataset    <- dataset[seq_len(cutoff), ]
cutoff.ohe <- round(0.1 * nrow(dataset.ohe))
dataset.ohe <- dataset.ohe[seq_len(cutoff.ohe), ]

set.seed(7)
test.index  <- createDataPartition(dataset$ARR_DELAY, p = 0.7, list = FALSE)
testdf      <- dataset[-test.index, ]
traindf     <- dataset[ test.index, ]
testdf.ohe  <- dataset.ohe[-test.index, ]
traindf.ohe <- dataset.ohe[ test.index, ]

# 7.0 Categorical variable correlations ==================================================
subset   <- c(5:7, 1)
GKmatrix <- GKtauDataframe(traindf[, subset])
plot(GKmatrix)
# -> Reference: https://cran.r-project.org/web/packages/GoodmanKruskal/vignettes/GoodmanKruskal.html
# -> GK tau quantifies how much knowing one variable reduces uncertainty in another.

# 7.5 Numerical variable correlations ====================================================
# -> Reference: http://www.sthda.com/english/wiki/visualize-correlation-matrix-using-correlogram
cor.mtest <- function(mat, ...) {
  mat   <- as.matrix(mat)
  n     <- ncol(mat)
  p.mat <- matrix(NA, n, n)
  diag(p.mat) <- 0
  for (i in 1:(n - 1)) {
    for (j in (i + 1):n) {
      tmp         <- cor.test(mat[, i], mat[, j], ...)
      p.mat[i, j] <- p.mat[j, i] <- tmp$p.value
    }
  }
  colnames(p.mat) <- rownames(p.mat) <- colnames(mat)
  p.mat
}

cor   <- cor(traindf[, c(2:3, 7:12)])
p.mat <- cor.mtest(traindf[, c(2:3, 7:12)])

col <- colorRampPalette(c("#BB4444", "#EE9988", "#FFFFFF", "#77AADD", "#4477AA"))
corrplot(cor, method = "color", col = col(200), type = "upper", order = "hclust",
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         p.mat = p.mat, sig.level = 0.01, diag = FALSE)
# -> Pairs with p > 0.05 are considered insignificant and are crossed out.
# -> Low inter-feature correlations are generally favourable for model stability.

# 8.0 Evaluate Algorithms ================================================================
control <- trainControl(
  method       = "cv",
  number       = 5,
  verboseIter  = TRUE,
  returnData   = FALSE,
  returnResamp = "all",
  allowParallel = TRUE
)
metric <- "Accuracy"

# XGBoost (regression) – initial exploration
xgbTreeGrid <- expand.grid(
  nrounds          = c(100, 200),
  max_depth        = seq(7, 10, by = 1),
  eta              = 0.1,
  gamma            = 0,
  colsample_bytree = 1.0,
  subsample        = 1.0,
  min_child_weight = 4
)
set.seed(7)
system.time(fit.xgb.reg <- caret::train(ARR_DELAY ~ ., data = traindf.ohe, trControl = control,
                                        tuneGrid = xgbTreeGrid, metric = metric,
                                        method = "xgbTree", nthread = 4))

# Linear regression baselines
set.seed(7)
system.time(fit.lm  <- caret::train(ARR_DELAY ~ ., data = traindf,     trControl = control, metric = metric, method = "lm"))
# -> Runtime: 198.81 s

set.seed(7)
system.time(fit.lm1 <- caret::train(ARR_DELAY ~ ., data = traindf.ohe, trControl = control, metric = metric, method = "lm"))
# -> Runtime: 189.92 s

set.seed(7)
system.time(fit.lm2 <- caret::train(
  ARR_DELAY ~ . - ORIGIN_AIRPORT_LAT - ORIGIN_AIRPORT_LONG - DEST_AIRPORT_LAT - DEST_AIRPORT_LONG,
  data = traindf.ohe, trControl = control, metric = metric, method = "lm"))

set.seed(7)
system.time(fit.glm    <- caret::train(ARR_DELAY ~ ., data = traindf.ohe, method = "glm",    metric = metric, trControl = control))
# -> Runtime: 437.04 s

set.seed(7)
system.time(fit.glmnet <- caret::train(ARR_DEL15 ~ ., data = traindf.ohe, method = "glmnet", metric = metric, trControl = control))
# -> Runtime: 275.94 s

set.seed(7)
system.time(fit.nn     <- caret::train(ARR_DELAY ~ ., data = traindf.ohe, method = "nnet",   metric = metric, trControl = control))
# -> Runtime: 4876.75 s

# XGBoost (classification) ===============================================================
xgbgrid <- expand.grid(
  nrounds          = c(100, 200),
  eta              = 0.01,
  max_depth        = c(9, 10),
  gamma            = 0,
  colsample_bytree = c(0.4, 0.5),
  min_child_weight = 1,
  subsample        = 1
)
set.seed(7)
system.time(fit.xgb <- caret::train(DELAY_GROUPS ~ ., data = traindf.ohe, trControl = control,
                                    tuneGrid = xgbgrid, metric = metric, method = "xgbTree",
                                    verbose = 1, num_class = 7))
# -> Runtime: 7680.36 s
# -> Best: nrounds = 200, max_depth = 10, eta = 0.01, colsample_bytree = 0.5
fit.xgb$bestTune
plot(fit.xgb)

predictions.xgb <- predict(fit.xgb, testdf.ohe)
caret::confusionMatrix(predictions.xgb, testdf.ohe$DELAY_GROUPS)

# Boosted Logistic Regression ============================================================
set.seed(7)
system.time(fit.LogitBoost <- caret::train(DELAY_GROUPS ~ ., data = traindf.ohe,
                                           method = "LogitBoost", metric = metric, trControl = control))
# -> Runtime: 927.15 s

set.seed(7)
system.time(fit.LogitBoost1 <- caret::train(DELAY_GROUPS ~ ., data = traindf.ohe,
                                            method = "LogitBoost", metric = metric,
                                            trControl = control, preProcess = "BoxCox"))
# -> Runtime: 948.52 s

# CART ===================================================================================
set.seed(7)
system.time(fit.cart <- caret::train(DELAY_GROUPS ~ ., data = traindf,
                                     method = "rpart", parms = list(split = "information"),
                                     metric = metric, trControl = control, tuneLength = 10))
# -> Runtime: 540.52 s

set.seed(7)
system.time(fit.cart1 <- caret::train(DELAY_GROUPS ~ ., data = traindf,
                                      method = "rpart", parms = list(split = "gini"),
                                      metric = metric, trControl = control, tuneLength = 10))
# -> Runtime: 557.76 s

predictions.cart1 <- predict(fit.cart1, testdf)
caret::confusionMatrix(predictions.cart1, testdf$DELAY_GROUPS)

# Neural Network =========================================================================
nnetGrid <- expand.grid(size  = seq(from = 1, to = 10, by = 1),
                        decay = seq(from = 0.1, to = 0.5, by = 0.1))
set.seed(7)
system.time(fit.nnet <- caret::train(DELAY_GROUPS ~ ., data = traindf,
                                     method = "nnet", metric = metric, trControl = control))
# -> Runtime: 334.23 s

set.seed(7)
system.time(fit.nnet1 <- caret::train(DELAY_GROUPS ~ ., data = traindf.ohe,
                                      method = "nnet", metric = metric, trControl = control,
                                      preProcess = "BoxCox", tuneLength = 10))
# -> Runtime: 574.64 s

set.seed(7)
system.time(fit.nnet2 <- caret::train(DELAY_GROUPS ~ ., data = traindf.ohe,
                                      method = "nnet", metric = metric, trControl = control,
                                      tuneGrid = nnetGrid))
# -> Runtime: 2527 s  |  Final: size = 1, decay = 0.4

# Multi-Layer Perceptron =================================================================
set.seed(7)
system.time(fit.mlp <- caret::train(DELAY_GROUPS ~ ., data = traindf.ohe,
                                    method = "mlp", preProcess = "BoxCox",
                                    metric = "Accuracy", trControl = control))
# -> Runtime: 794.86 s

# 9.0 Compare Algorithms =================================================================
results <- resamples(list(
  lm  = fit.lm,
  lm1 = fit.lm1,
  lm2 = fit.lm2
))
summary(results)
dotplot(results)
dotplot(results, metric = metric)

# Evaluate the best model on the held-out test set
predictions.LogitBoost1 <- predict(fit.LogitBoost, newdata = testdf.ohe)
predictions.xgb         <- predict(fit.xgb,        newdata = testdf.ohe)

result.LogitBoost1 <- caret::confusionMatrix(predictions.LogitBoost1, testdf.ohe$DELAY_GROUPS)
result.xgb         <- caret::confusionMatrix(predictions.xgb,         testdf.ohe$DELAY_GROUPS)

print(result.LogitBoost1)
# -> Accuracy: 0.6935  –  mostly predicts no_delay; metric choice matters.
print(result.xgb)
# -> Accuracy: 0.6433  –  predictions spread across all 7 classes.
# -> Conclusion: accuracy is misleading; AUC or balanced accuracy is preferred.

# 11.0 Visualising Results ===============================================================
# (ROC curves – re-enable once AUC-based models are trained)
# library(pROC)
# colors <- randomColor(count = 10, hue = "random", luminosity = "dark")
# roc1 <- roc(testdf$DELAY_GROUPS, predictions.cart.prob, col = colors[1], ...)

# 12.0 Delay Prediction Function =========================================================
# -> Adapted from: https://jessesw.com/Air-Delays/

# 12.1 max_num_flights helper ============================================================
# Selects the airport ID with the highest departure count from a list of candidates.
max_num_flights <- function(codes) {
  if (length(codes) < 1) {
    print("No matching airports found. Please check the airport name and try again.")
    return(NULL)
  }
  num_store <- vector("list", length(codes))
  for (i in seq_along(codes)) {
    num_store[[i]] <- sum(grepl(codes[i], dataset$ORIGIN_AIRPORT_ID))
  }
  max_count <- max(unlist(num_store))
  max_idx   <- match(max_count, num_store)
  return(codes[max_idx])
}

# Quick tests
codes  <- c(13930, 11298)
codes1 <- c(11703, 12478, 12541, 12545, 12546, 12548, 12953, 13784, 15346, 15859)
max_num_flights(codes1)

# 12.2 delay_prediction function =========================================================
# Takes user-facing flight parameters and returns the predicted delay class.
delay_prediction <- function(origin    = "Fort Worth",
                             destination = "Chicago",
                             carrier   = "American",
                             dept_time = 17,
                             arr_time  = 19,
                             month     = 5,
                             day       = 15,
                             weekday   = "Wednesday") {

  carrier_dict <- list(
    "Endeavor" = 1, "American" = 2, "Alaska" = 3, "JetBlue" = 4, "Delta" = 5,
    "ExpressJet" = 6, "Frontier" = 7, "AirTran" = 8, "Hawaiian" = 9, "Envoy" = 10,
    "SkyWest" = 11, "United" = 12, "US Airways" = 13, "Virgin" = 14,
    "Southwest" = 15, "Mesa" = 16
  )
  weekday_dict <- list(
    "Monday" = 1, "Tuesday" = 2, "Wednesday" = 3, "Thursday" = 4,
    "Friday" = 5, "Saturday" = 6, "Sunday" = 7
  )

  # Resolve airport codes from city/airport name strings
  origin_codes      <- grep(origin,      airport_lookupDF$Description)
  destination_codes <- grep(destination, airport_lookupDF$Description)

  origin_code      <- max_num_flights(as.list(airport_lookupDF[origin_codes,      ][1])$Code)
  destination_code <- max_num_flights(as.list(airport_lookupDF[destination_codes, ][1])$Code)

  # Look up route distance from historical data
  distance    <- dataset$DISTANCE[dataset$ORIGIN_AIRPORT_ID == origin_code &
                                  dataset$DEST_AIRPORT_ID   == destination_code][1]
  carrier_num <- carrier_dict[[carrier]]
  weekday_num <- weekday_dict[[weekday]]

  # Build a single-row data frame for prediction
  flight_row <- data.frame(
    DAY_OF_MONTH    = as.numeric(day),
    DAY_OF_WEEK     = as.numeric(weekday_num),
    CARRIER         = as.factor(carrier_num),
    ORIGIN_AIRPORT_ID = as.factor(origin_code),
    DEST_AIRPORT_ID = as.factor(destination_code),
    CRS_DEP_TIME    = as.numeric(dept_time),
    CRS_ARR_TIME    = as.numeric(arr_time),
    CRS_ELAPSED_TIME = as.numeric(arr_time - dept_time),
    DISTANCE        = as.numeric(distance)
  )

  # Apply one-hot encoding and generate prediction
  dmy1          <- dummyVars(" ~ .", data = flight_row)
  flight_row_ohe <- data.frame(predict(dmy1, newdata = flight_row))

  prediction <- predict(fit.LogitBoost1, newdata = testdf.ohe)
  cat("Predicted delay category:", as.character(prediction[1]), "\n")
  return(invisible(prediction))
}

# 12.3 lookupAirportData functions =======================================================
# Load the airport reference table
airportData     <- read.csv("data/Airport_Data.csv", header = TRUE, stringsAsFactors = FALSE)
AIRPORT_ID_LIST <- airportData$AIRPORT_ID
LATITUDE_LIST   <- airportData$LATITUDE
LONGITUDE_LIST  <- airportData$LONGITUDE

lookupAirportData <- function(AIRPORT_ID, RETURN) {
  row.index          <- match(AIRPORT_ID, AIRPORT_ID_LIST)
  column.of.interest <- airportData[, RETURN]
  return(column.of.interest[row.index])
}

lookupLatitude <- function(AIRPORT_ID) {
  row.index <- match(AIRPORT_ID, AIRPORT_ID_LIST)
  return(LATITUDE_LIST[row.index])
}

lookupLongitude <- function(AIRPORT_ID) {
  row.index <- match(AIRPORT_ID, AIRPORT_ID_LIST)
  return(LONGITUDE_LIST[row.index])
}

# 13.0 Conclusions =======================================================================
# -> XGBoost (xgbTree) offered the best balance between prediction spread and CV accuracy.
# -> Accuracy alone is a misleading metric for imbalanced multiclass problems.
# -> Balanced accuracy or AUC should be used for final model selection.
# -> The delay prediction function (Section 12.2) requires further work to fully
#    integrate preprocessing and OHE into a single user-facing pipeline.
