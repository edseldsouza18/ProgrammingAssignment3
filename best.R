best <- function(state, outcome) {
  # Read data — handle "Not Available" as NA
  outcome_data <- read.csv("outcome-of-care-measures.csv",
                           colClasses = "character",
                           na.strings = "Not Available")
  
  # Validate state
  if (!state %in% outcome_data$State) {
    stop("invalid state")
  }
  
  # Validate outcome & map to column
  outcome_cols <- c("heart attack" = "11", 
                    "heart failure" = "17", 
                    "pneumonia" = "23")
  if (!(outcome %in% names(outcome_cols))) {
    stop("invalid outcome")
  }
  col_num <- as.integer(outcome_cols[outcome])
  
  # Subset data for that state
  state_data <- outcome_data[outcome_data$State == state, ]
  
  # Extract hospital names and outcome rates
  hospitals <- state_data[, 2]  # Hospital.Name (col 2)
  rates <- as.numeric(state_data[, col_num])  # Convert to numeric
  
  # Remove NAs
  valid <- !is.na(rates)
  hospitals <- hospitals[valid]
  rates <- rates[valid]
  
  # Handle edge case: no valid data
  if (length(rates) == 0) {
    stop("no valid data for this state/outcome")
  }
  
  # Find index of minimum rate; break ties alphabetically by hospital name
  # Sort by rate first, then by hospital name (for ties)
  df <- data.frame(hospital = hospitals, rate = rates, stringsAsFactors = FALSE)
  df <- df[order(df$rate, df$hospital), ]  # ascending rate → then alphabetical
  df$hospital[1]
}
