# Prediction of US Domestic Flight Delays

**Author: Varun**

## Introduction

This document summarises the work completed for the flight delay prediction project. The goal was to build a machine learning system that predicts whether a domestic US flight will be delayed by 15 minutes or more at arrival, using only information available at the time of booking.

![](scripts/dataviz_files/figure-html/carriers.png)

Flight delays are a frequently occurring reality of commercial air travel. In 2017, approximately 23% of all domestic US flights — over a million individual journeys — were delayed. A flight is considered on-time if it arrives fewer than 15 minutes after its scheduled time, per the United States Bureau of Transportation Statistics.

Delayed flights cause significant disruption: passengers may miss connections, arrive late for critical engagements, or face extended waits. Despite this, popular booking platforms such as kayak.com, skyscanner.net, and hipmunk.com do not surface predicted delay information. Google Flights only introduced a delay-prediction feature in early 2018.

**The aim of this project was to use historical 2017 flight data to train a model capable of predicting the probability of delay for any given flight**, so that the system can be deployed within a booking-time interface to help passengers compare airlines on a given route.

---

## Data

The US Department of Transportation publishes domestic flight performance data by month. Data from all 12 months of 2017 was used, covering:

- **5,674,621** flight observations
- **320** airports
- **12** carriers
- Approximately **680 MB** in raw CSV format (compressed to ~47 MB as an RData file)

Older data was excluded because changes in airline procedures, regulations, and scheduling systems reduce its relevance to 2018 predictions.

---

## Investigation

The following sections summarise the exploratory data analysis. All results below use data preprocessed with `source("scripts/mainForAnalysis.R")`.

---

### Dataset Structure

The preprocessed dataset contains 68,812 observations and 47 variables, including numeric, categorical, binary, and date types.

```
## 'data.frame':  68812 obs. of  47 variables:
##  $ MONTH                               : Factor w/ 12 levels
##  $ DAY_OF_MONTH                        : Factor w/ 31 levels
##  $ DAY_OF_WEEK                         : Factor w/ 7 levels
##  $ FL_DATE                             : Date
##  $ CARRIER                             : Factor w/ 12 levels
##  $ ORIGIN_AIRPORT_ID                   : Factor w/ 312 levels
##  $ DEST_AIRPORT_ID                     : Factor w/ 312 levels
##  $ CRS_DEP_TIME                        : int
##  $ CRS_ARR_TIME                        : int
##  $ ARR_DELAY                           : num
##  $ ARR_DEL15                           : Factor w/ 2 levels
##  $ DELAY_GROUPS                        : Factor w/ 7 levels
##  $ DEP_TIME_BINS                       : Factor w/ 24 levels
##  $ ARR_TIME_BINS                       : Factor w/ 24 levels
##  $ ORIGIN_AIRPORT_LAT                  : num
##  $ ORIGIN_AIRPORT_LONG                 : num
##  $ DEST_AIRPORT_LAT                    : num
##  $ DEST_AIRPORT_LONG                   : num
##  $ ORIGIN_AIRPORT_SIZE                 : num
##  $ DEST_AIRPORT_SIZE                   : num
##  $ ORIGIN_AIRPORT_STATE_NAME           : Factor w/ 50 levels
##  $ DEST_AIRPORT_STATE_NAME             : Factor w/ 50 levels
##  ...
```

Out of approximately 5.7 million flights, 1,029,474 were delayed by 15 minutes or more — a naive delay probability of roughly 20%.

---

### Delay Causes

Delays are recorded by cause in the dataset. Each cause column stores the number of minutes attributable to that cause for delayed flights; non-delayed flights have `NA`.

| Cause | Description |
|-------|-------------|
| Carrier | Issues within the airline's control (crew, maintenance, baggage, fuelling) |
| National Aviation System (NAS) | Non-extreme weather, heavy traffic, ATC, airport operations |
| Extreme Weather | Conditions that prevent safe flight operations |
| Security | Evacuation of terminal, re-boarding due to security breach, long queues |
| Late Aircraft | Prior flight delayed, causing the aircraft to arrive late |

---

## Methodology

The modelling pipeline follows these steps:

1. **Data import** – load the 2017 sampled RData file
2. **Preprocessing** – type conversion, time binning, lat/long lookup, airport size derivation
3. **Cleaning** – remove rows with missing `ARR_DELAY`, diverted, or cancelled flights
4. **Feature engineering** – select final features; optionally apply one-hot encoding
5. **Resampling** – balance the training set (equal delayed and on-time rows)
6. **Model training** – 5-fold cross-validation, balanced accuracy as the optimisation metric
7. **Model comparison** – dot-plot of cross-validated results across all algorithms
8. **Stacking** – use out-of-fold predictions from top models as input to a meta-learner

![](methodology.png)

---

## Models Trained

| Model | Method | Notes |
|-------|--------|-------|
| CART (information gain) | `rpart` | Baseline decision tree |
| CART (Gini) | `rpart` | Alternative split criterion |
| Logistic Regression | `glm` | OHE features required |
| Regularised Logistic Regression | `regLogistic` | L1 penalty |
| C5.0 Decision Tree | `C5.0` | Iteratively tuned trials parameter |
| GBM | `gbm` | Stochastic gradient boosting |
| XGBoost | `xgbTree` | Best overall performer |
| Neural Network | `nnet` | Single hidden layer |
| LogitBoost | `LogitBoost` | Boosted logistic regression |
| Random Forest | `rf` | Slow to train; included for comparison |
| Stacked (Logistic) | `glm` (meta) | GBM + XGBoost base models |
| Stacked (Reg. Logistic) | `regLogistic` (meta) | GBM + XGBoost base models |

---

## Applying the Model

The `compareCarrierDelays()` function compares predicted delay probabilities across all carriers for a user-specified route and date, plotting results alongside 2017 historical flight volumes.

```r
compareCarrierDelays(
  origin       = "ATL",
  dest         = "LAX",
  month        = "Apr",
  day_of_month = 28,
  day_of_week  = "Sat",
  dept_time    = 1250,
  arr_time     = 1451
)
```

![](applicationofmodel1.png)
![](applicationofmodel2.png)

---

## Repository Structure

```
.
├── data/                          # Flight data and airport lookup tables
├── functions/                     # Modular R function files
│   ├── preprocess.R
│   ├── clean.R
│   ├── engineerFeatures.R
│   ├── splitIntoTrainAndTest.R
│   ├── resampleCustom.R
│   ├── trainModel.R
│   ├── predictDelays.R
│   ├── compareCarrierDelays.R
│   ├── displayDelayProbabilities.R
│   ├── lookupAirportData.R
│   ├── appendAirportData.R
│   ├── analyzeCausesOfDelay.R
│   ├── UnivariateAnalysis.R
│   ├── multivariateAnalysis.R
│   ├── linecharts.R
│   ├── fte_theme.R
│   └── ...
├── scripts/
│   ├── main.R                     # Primary training and evaluation script
│   ├── mainForAnalysis.R          # Exploratory analysis pipeline
│   ├── analyzeEntireDataset.R     # Full-dataset airport statistics
│   ├── sourceFunctions.R          # Convenience script to load all functions
│   ├── dataviz.Rmd                # R Notebook – full EDA with charts
│   └── dataviz.md                 # Rendered markdown version of the notebook
├── full code/
│   └── delay_prediction_030418.r  # Original monolithic exploratory script
├── plots/                         # Generated visualisation outputs
├── methodology.png
├── summarytable.png
├── applicationofmodel1.png
├── applicationofmodel2.png
└── README.md
```

---

## How to Run

1. Open `us_airline_delay_prediction.Rproj` in RStudio.
2. Run `source("scripts/main.R")` to train all models end-to-end.
3. Run `source("scripts/mainForAnalysis.R")` for exploratory data analysis only.
4. Individual functions can be tested by sourcing `scripts/sourceFunctions.R` first.

---

## Key Findings

- **XGBoost** consistently achieved the highest balanced accuracy in cross-validation.
- **Balanced accuracy** is a more reliable metric than raw accuracy for this imbalanced dataset (~80% on-time flights).
- **Time of day**, **carrier**, **origin/destination state**, and **day of week** were the most important predictors.
- **Model stacking** (GBM + XGBoost → regularised logistic meta-learner) provided modest improvements over either base model alone.
- The best model correctly classifies **62.2%** of flights — a meaningful improvement over the 23% naive delay baseline.
