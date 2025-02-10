# ========================================================================================
# Analyse and visualise the root causes of flight delays
# Author: Varun
# Description: Breaks down delayed flights by cause (carrier, NAS, weather, security,
#              late aircraft) and plots the proportion of each cause as a bar chart.
# ========================================================================================
analyzeCausesOfDelay <- function(data) {
  d <- data

  # Subset flights where at least one delay cause is recorded
  delayedFlightsWithKnownReason <- subset(
    d,
    d$CARRIER_DELAY      > 0 |
    d$NAS_DELAY          > 0 |
    d$WEATHER_DELAY      > 0 |
    d$SECURITY_DELAY     > 0 |
    d$LATE_AIRCRAFT_DELAY > 0
  )

  totalNumDelayedFlights          <- as.numeric((count(d, ARR_DEL15))[2, 2])
  numDelayedFlightsWithReason     <- as.numeric(count(delayedFlightsWithKnownReason, ARR_DEL15)[1, 2])
  numDelayedFlightsWithUnknownReason <- totalNumDelayedFlights - numDelayedFlightsWithReason

  # Extract non-zero delay durations for each cause
  delayReason1 <- na.omit(d$CARRIER_DELAY[d$CARRIER_DELAY > 0])
  delayReason2 <- na.omit(d$NAS_DELAY[d$NAS_DELAY > 0])
  delayReason3 <- na.omit(d$WEATHER_DELAY[d$WEATHER_DELAY > 0])
  delayReason4 <- na.omit(d$SECURITY_DELAY[d$SECURITY_DELAY > 0])
  delayReason5 <- na.omit(d$LATE_AIRCRAFT_DELAY[d$LATE_AIRCRAFT_DELAY > 0])

  numReason1 <- length(delayReason1)
  numReason2 <- length(delayReason2)
  numReason3 <- length(delayReason3)
  numReason4 <- length(delayReason4)
  numReason5 <- length(delayReason5)

  # Compute percentage of delayed flights attributable to each cause
  percReason1 <- numReason1 / totalNumDelayedFlights * 100
  percReason2 <- numReason2 / totalNumDelayedFlights * 100
  percReason3 <- numReason3 / totalNumDelayedFlights * 100
  percReason4 <- numReason4 / totalNumDelayedFlights * 100
  percReason5 <- numReason5 / totalNumDelayedFlights * 100

  data_p <- data.frame(
    perc   = c(percReason1, percReason2, percReason3, percReason4, percReason5),
    reason = factor(
      c("Carrier", "National Aviation System", "Extreme Weather", "Security", "Late Aircraft"),
      levels = c("Carrier", "National Aviation System", "Extreme Weather", "Security", "Late Aircraft")
    )
  )

  par(mai = c(1, 2.3, 0.5, 0.5))
  g <- ggplot(data_p, aes(x = reason, y = perc, fill = reason, color = reason, alpha = 0.9)) +
    geom_bar(stat = "identity", width = 0.5) +
    geom_text(label = round(data_p$perc, digits = 2),
              hjust = 0.5, vjust = -0.75, color = "black", size = 4) +
    coord_flip() +
    labs(x = "Reasons for Delay", y = "Percentage [%]") +
    theme_light() +
    theme(
      plot.title  = element_text(size = 18, face = "bold", vjust = 3),
      axis.text   = element_text(size = 12),
      axis.title.x = element_text(color = "black", size = 13, face = "bold", vjust = -0.35),
      axis.title.y = element_text(color = "black", size = 13, face = "bold", vjust = 0.35)
    ) +
    theme(legend.position = "none") +
    ggtitle("Proportion of Flights with Recorded Cause of Delay") +
    coord_fixed(ratio = 0.06)
  g
}
