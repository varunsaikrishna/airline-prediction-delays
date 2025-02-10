# US Domestic Flight Delay Prediction – Data Visualisation

**Author: Varun**

## Introduction

This document presents a summary of the exploratory data analysis (EDA) conducted as part of the flight delay prediction project.

![](dataviz_files/figure-html/carriers.png)

Flight delays are a frequently occurring reality of commercial air travel. In 2017, 23% of all domestic US flights — over a million individual journeys — were delayed. Flights are classified as on-time if they arrive fewer than 15 minutes after their scheduled time, per the United States Bureau of Transportation Statistics.

Delayed flights cause significant disruption: passengers may miss connections, arrive late for critical meetings, or face extended waits. Despite this, popular booking platforms such as kayak.com, skyscanner.net, and hipmunk.com do not surface predicted delay information to help travellers make more informed choices. Google Flights only recently added a delay-prediction feature, as reported by Tech Crunch in January 2018.

**The aim of this project was to use historical data to develop a model for a flight delay prediction system** — providing delay probability information at booking time so passengers can compare airlines on a given route.

*This document focuses on data visualisation and exploratory data analysis.*

---

## Data

The US Department of Transportation publishes domestic flight data by month. All 12 months of 2017 data were used, giving:

- **5,674,621** flight observations
- **320** airports
- **12** carriers
- ~680 MB raw CSV → compressed to ~47 MB as an RData file

---

## Investigation

The following results use data preprocessed with `source("scripts/mainForAnalysis.R")`.

Out of approximately 5.7 million flights, **1,029,474** were delayed by 15 minutes or more — a naive delay probability of roughly **20%**.

Delay causes are recorded in numeric format. A value of `15` in `CARRIER_DELAY` means carrier issues caused 15 minutes of delay. The table below describes each cause:

| Reason | Description |
|--------|-------------|
| Carrier | Issues within the airline's control: maintenance, crew, baggage, fuelling. |
| Extreme Weather | Tornadoes, blizzards, hurricanes. |
| Late Aircraft | Prior flight arrived late; cascading delay to current flight. |
| National Aviation System | Non-extreme weather, airport ops, heavy traffic, ATC. |
| Security | Terminal evacuation, re-boarding after security breach, extended screening. |

The three largest causes are the **National Aviation System**, **late aircraft**, and **carrier issues**. The cascading effect of a single delayed aircraft on subsequent flights explains why late aircraft is such a prominent category.

---

## Carrier Analysis

### Average Length of Delay per Carrier

Virgin America (VX), JetBlue (B6), and ExpressJet (EV) have the longest average delays. United (UA), Delta (DL), Alaska (AS), and Hawaiian (HA) perform best.

Market share appears to correlate with delay performance: major carriers with large domestic networks (Delta, United, American) tend to show lower average delays, likely because they have greater resources for schedule recovery.

![](dataviz_files/figure-html/USDomesticFlightsMarketShare.png)

*Source: [The Statistics Portal — Domestic market share of leading US airlines, April 2017–March 2018](https://www.statista.com/statistics/250577/domestic-market-share-of-leading-us-airlines/)*

### Proportion of Flights Delayed per Carrier

The pattern closely mirrors average delay length, confirming which carriers are most prone to delays and which are most reliable.

---

## Temporal Patterns

### By Month

Delay rates peak in **June, July, and August**. Hot, less-dense air reduces wing lift, making takeoffs harder and leading airlines to delay or cancel flights during extreme heat events. In June 2017, American Airlines grounded 20 flights out of Phoenix Sky Harbor due to intense heat.

**November** was the best month for travellers, with the shortest average delays and lowest delay proportion.

### By Day of Week

**Mondays and Fridays** have the highest delay proportions, consistent with peak business travel. **Saturdays** have the lowest delay rates.

### By Hour of Day

Both departure and arrival delay rates climb steadily through the day, peaking around **20:00–21:00**. The accumulation of delays from earlier flights drives this pattern. Early-morning proportions are elevated but somewhat misleading due to the small number of flights in those hours.

---

## Feature Engineering Notes

The EDA above informed the following feature engineering decisions:

- **Minutes after midnight**: HHMM times were converted to total minutes since 00:00 to expose the linear time-of-day relationship with delay risk.
- **Squared time features**: Added to capture any quadratic pattern; dropped after showing no improvement in balanced accuracy.
- **Airport size**: 2017 total departures per airport added as origin/destination features to proxy congestion. Dropped after reducing balanced accuracy to ~0.59 and rarely appearing in top-20 variable importance rankings.
- **Time bins**: CRS_ARR_TIME, CRS_DEP_TIME, MONTH, DAY_OF_WEEK, and DAY_OF_MONTH were discretised so models can capture non-linear patterns without parametric assumptions.

---

## Methodology

![methodology](dataviz_files/figure-html/methodology.png)

---

## Summary of Results

![summarytable](dataviz_files/figure-html/summarytable.png)

**Best models** (by balanced accuracy):

| Rank | Model | Overall Acc. | Balanced Acc. |
|------|-------|-------------|---------------|
| 1 | Stacked (Logistic) | 62.2% | 62.6% |
| 2 | XGBoost | 61.3% | 62.5% |
| 3 | Stacked (Reg. Logistic) | 62.1% | 62.4% |

**XGBoost** stands out for combining strong performance with a fast training time of only **20.9 seconds** versus hundreds of seconds for GBM and other alternatives.

The best model achieves:
- **Sensitivity 61.1%** — correctly identifies on-time flights
- **Specificity 64.2%** — correctly identifies delayed flights

Compared to the naive 23% base rate for delays, the model increases the probability of correctly predicting a delay from **23% → 64.2%** — a **+41 percentage-point** improvement.

---

## Application of the Model

The `compareCarrierDelays()` function accepts a route, date, and time, then plots delay predictions for all carriers that operated that route in 2017, alongside historical flight volume.

- **Red bar** = model predicts delay
- **Green bar** = model predicts on-time
- Bar length = model confidence

For 30,000 test flights, overall accuracy was **62.2%**.

![applicationofmodel1](dataviz_files/figure-html/applicationofmodel1.png)

*Figure 10: Overview of inputs and outputs of the Flight Delay Prediction System.*

![applicationofmodel2](dataviz_files/figure-html/applicationofmodel2.png)

*Figure 11: Output for ATL → LAX, departing 12:50, arriving 14:51, Saturday 28 April.*

---

## Conclusion

The best model (XGBoost, trained on 70,000 flights) achieved an **AUC of 68.1%**. Benchmarked against a 2016 CrowdAnalytix flight delay prediction competition (similar BTS data, 2014–2015), this result would have ranked **19th out of 664 submissions** (winning AUC: 70.9%).

Key contributions:
- A competitive predictive model constrained to booking-time features
- A functional R-based prediction system displaying per-carrier delay probabilities
- Correct classification of **62.2%** of flights — a meaningful improvement over the 23% naive baseline
