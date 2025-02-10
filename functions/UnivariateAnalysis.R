# ========================================================================================
# Univariate Analysis Function
# Author: Varun
# Description: Generates histograms and kernel density plots for each feature.
#              Typically called on traindf (70% of the original dataset).
# Reference: https://www.kaggle.com/notaapple/detailed-exploratory-data-analysis-using-r
# ========================================================================================
univariateAnalysis <- function(data) {

  # Helper: bar chart of a single column
  plotHist <- function(data_in, i) {
    df <- data.frame(x = data_in[[i]])
    p  <- ggplot(data = df, aes(x = factor(x))) +
      stat_count() +
      xlab(colnames(data_in)[i]) +
      theme_light() +
      theme(axis.text.x = element_text(angle = 90, hjust = 1))
    return(p)
  }

  # Helper: kernel density plot of a single numerical column
  plotDen <- function(data_in, i) {
    df <- data.frame(x = data_in[[i]], delay_groups = data_in$DELAY_GROUPS)
    p  <- ggplot(data = df) +
      geom_line(aes(x = x), stat = "density", size = 1, alpha = 1.0) +
      xlab(paste0(colnames(data_in)[i], "\n",
                  "Skewness: ", round(skewness(data_in[[i]], na.rm = TRUE), 2))) +
      theme_light()
    return(p)
  }

  # Helper: arrange a list of plots into a grid
  doPlots <- function(data_in, fun, ii, ncol = 3) {
    pp <- list()
    for (i in ii) {
      pp <- c(pp, list(fun(data_in = data_in, i = i)))
    }
    do.call("grid.arrange", c(pp, ncol = ncol))
  }

  # Kernel density plots for numerical features
  doPlots(data, fun = plotDen,  ii = 1:3,   ncol = 2)
  doPlots(data, fun = plotDen,  ii = 8:12,  ncol = 2)
  doPlots(data, fun = plotDen,  ii = 13:17, ncol = 2)
  doPlots(data, fun = plotHist, ii = 8:9,   ncol = 1)

  # Normality test on ARR_DELAY
  install.packages("nortest")
  library(nortest)
  ad.test(data$ARR_DELAY)
  cvm.test(data$ARR_DELAY)

  # Bar plots for selected categorical features
  doPlots(data, fun = plotHist, ii = 5,  ncol = 1)
  doPlots(data, fun = plotHist, ii = 20, ncol = 1)

  # Day-of-month and month histograms
  hist(data$DAY_OF_MONTH, breaks = 30, xlim = c(0, 30))
  hist(data$MONTH,        breaks = 12, xlim = c(0, 12))
}
