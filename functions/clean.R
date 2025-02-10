# ========================================================================================
# Data Cleaning Function
# Author: Varun
# Description: Removes rows with missing or invalid values from the preprocessed dataset.
#              Rows with missing ARR_DELAY, missing time bins, diverted flights, and
#              cancelled flights are all excluded.
# ========================================================================================
clean <- function(data) {
  data <- data %>%
    filter(!is.na(ARR_DELAY))    %>%   # drop rows where arrival delay is unknown
    filter(!is.na(DEP_TIME_BINS)) %>%  # drop rows where departure bin is undefined
    filter(!is.na(ARR_TIME_BINS)) %>%  # drop rows where arrival bin is undefined
    filter(DIVERTED  == 0)        %>%  # exclude diverted flights
    filter(CANCELLED == 0)             # exclude cancelled flights
}

# Notes on missing-value handling:
#   Rows with missing ARR_DELAY account for ~2.3% of the total dataset.
#   Since the fraction is small, removing them introduces negligible bias.
#
# Visualisation of missingness (disabled by default):
# plot_Missing <- function(data_in, title = NULL) {
#   temp_df <- as.data.frame(ifelse(is.na(data_in), 0, 1))
#   temp_df <- temp_df[, order(colSums(temp_df))]
#   data_temp <- expand.grid(list(x = 1:nrow(temp_df), y = colnames(temp_df)))
#   data_temp$m <- as.vector(as.matrix(temp_df))
#   data_temp <- data.frame(x = unlist(data_temp$x),
#                           y = unlist(data_temp$y),
#                           m = unlist(data_temp$m))
#   ggplot(data_temp) +
#     geom_tile(aes(x = x, y = y, fill = factor(m))) +
#     scale_fill_manual(values = c("white", "black"),
#                       name   = "Missing\n(0=Yes, 1=No)") +
#     theme_light() + ylab("") + xlab("") + ggtitle(title)
# }
# plot_Missing(dataset[, (colSums(is.na(dataset)) > 0)], title = "Missing Values")
