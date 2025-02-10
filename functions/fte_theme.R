# ========================================================================================
# Custom ggplot2 theme inspired by FiveThirtyEight styling
# Author: Varun
# Description: Generates a grey-background theme with subtle gridlines,
#              suitable for clean data visualisations.
# ========================================================================================
library(RColorBrewer)
library(scales)
library(viridis)

fte_theme <- function() {

  # Build the colour palette from RColorBrewer Greys
  palette             <- brewer.pal("Greys", n = 9)
  color.background    <- palette[2]
  color.grid.major    <- palette[3]
  color.axis.text     <- palette[6]
  color.axis.title    <- palette[7]
  color.title         <- palette[9]

  # Compose theme elements
  theme_bw(base_size = 9) +

    # Chart region background
    theme(panel.background  = element_rect(fill = color.background, color = color.background)) +
    theme(plot.background   = element_rect(fill = color.background, color = color.background)) +
    theme(panel.border      = element_rect(color = color.background)) +

    # Grid lines
    theme(panel.grid.major  = element_line(color = color.grid.major, size = 0.25)) +
    theme(panel.grid.minor  = element_blank()) +
    theme(axis.ticks        = element_blank()) +

    # Legend (hidden by default)
    theme(legend.position   = "none") +
    theme(legend.background = element_rect(fill = color.background)) +
    theme(legend.text       = element_text(size = 7, color = color.axis.title)) +

    # Titles and axis labels
    theme(plot.title         = element_text(color = color.title, size = 10, vjust = 1.25)) +
    theme(axis.text.x        = element_text(size = 7, color = color.axis.text)) +
    theme(axis.text.y        = element_text(size = 7, color = color.axis.text)) +
    theme(axis.title.x       = element_text(size = 8, color = color.axis.title, vjust = 0)) +
    theme(axis.title.y       = element_text(size = 8, color = color.axis.title, vjust = 1.25)) +

    # Plot margins
    theme(plot.margin = unit(c(0.35, 0.2, 0.3, 0.35), "cm"))
}
