rankhospital <- function(state, outcome, num = "best") {
  # Read data
  outcome_data <- read.csv("outcome-of-care-measures.csv",
                           colClasses = "character",
                           na.strings = "Not Available")
  
  # Validate state
  if (!state %in% outcome_data$State) {
    stop("invalid state")
  }
  
  # Validate outcome
  outcome_cols <- c("heart attack" = "11", 
                    "heart failure" = "17", 
                    "pneumonia" = "23")
  if (!(outcome %in% names(outcome_cols))) {
    stop("invalid outcome")
  }
  col_num <- as.integer(outcome_cols[outcome])
  
  # Subset
  state_data <- outcome_data[outcome_data$State == state, ]
  
  # Extract & clean
  hospitals <- state_data[, 2]
  rates <- as.numeric(state_data[, col_num])
  
  valid <- !is.na(rates)
  hospitals <- hospitals[valid]
  rates <- rates[valid]
  
  if (length(rates) == 0) {
    stop("no valid data for this state/outcome")
  }
  
  # Build ranked data frame
  df <- data.frame(hospital = hospitals, rate = rates, stringsAsFactors = FALSE)
  # Sort: by rate (asc), then by hospital (asc) to break ties
  df <- df[order(df$rate, df$hospital), ]
  
  # Handle "best", "worst", or integer
  if (num == "best") {
    return(df$hospital[1])
  } else if (num == "worst") {
    return(df$hospital[nrow(df)])
  } else if (is.numeric(num) && num > 0 && num <= nrow(df)) {
    return(df$hospital[num])
  } else {
    return(NA)
  }
}
