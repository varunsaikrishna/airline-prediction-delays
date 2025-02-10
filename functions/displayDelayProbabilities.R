# ========================================================================================
# displayDelayProbabilities – plot predicted delay probabilities as a bar chart
# Author: Varun
#
# Description:
#   Renders a horizontal bar chart showing the predicted probability for each of the
#   seven delay categories.  The first bar (no delay) is coloured green; all delay
#   categories are coloured red to draw immediate visual attention to delay risk.
#
# Inputs:
#   probabilities – named numeric vector of length 7, one value per delay class
#   title         – character string used as the plot title
# ========================================================================================
displayDelayProbabilities <- function(probabilities, title) {
  # Width of each bar: the "60-120 min" category is drawn 4x wider to reflect its range
  barWidths <- c(1, 1, 1, 1, 1, 4, 1)

  barplot(
    probabilities,
    horiz    = FALSE,
    las      = 1,
    main     = title,
    xlab     = "Delay Category (minutes)",
    ylab     = "Predicted Probability",
    names.arg = c("<0", "0-15", "15-30", "30-45", "45-60", "60-120", ">120"),
    col      = c("green", "red", "red", "red", "red", "red", "red"),
    width    = barWidths,
    cex.names = 1.0
  )
}

# Self-test with synthetic probabilities
test.probabilities <- c(0.50, 0.17, 0.13, 0.10, 0.05, 0.02, 0.03)
displayDelayProbabilities(test.probabilities, "Test Plot – displayDelayProbabilities")
