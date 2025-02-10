# ========================================================================================
# max_num_flights – select the busiest airport from a list of candidate airport IDs
# Author: Varun
#
# Description:
#   Given a list of airport ID codes and the raw flight data frame, this function
#   counts how many times each airport appears as an origin and returns the ID of
#   the airport with the highest departure count.  Used inside the delay-prediction
#   workflow to disambiguate city names that map to multiple airport IDs.
#
# Inputs:
#   codes  – character or numeric vector of AIRPORT_ID values to compare
#   data   – flight data frame that contains an ORIGIN_AIRPORT_ID column
#
# Output:
#   The single airport ID from `codes` that appears most frequently as an origin.
# ========================================================================================
max_num_flights <- function(codes, data) {

  if (length(codes) < 1) {
    print("No matching airports found. Please check the city or airport name and try again.")
    return(NULL)
  }

  # Count departures for each candidate airport ID
  num_store <- vector("list", length(codes))
  for (i in seq_along(codes)) {
    num_store[[i]] <- sum(grepl(codes[i], data$ORIGIN_AIRPORT_ID))
  }

  # Identify and return the airport with the highest departure count
  max_count <- max(unlist(num_store))
  max_idx   <- match(max_count, num_store)
  return(codes[max_idx])
}

# Usage examples (disabled):
# codes  <- c(13930, 11298)
# codes1 <- c(11703, 12478, 12541, 12545, 12546, 12548, 12953, 13784, 15346, 15859)
# max_num_flights(codes1, dataset)
