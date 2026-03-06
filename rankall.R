rankall <- function(outcome, num = "best") {
  # Read data
  outcome_data <- read.csv("outcome-of-care-measures.csv",
                           colClasses = "character",
                           na.strings = "Not Available")
  
  # Validate outcome
  outcome_cols <- c("heart attack" = "11", 
                    "heart failure" = "17", 
                    "pneumonia" = "23")
  if (!(outcome %in% names(outcome_cols))) {
    stop("invalid outcome")
  }
  col_num <- as.integer(outcome_cols[outcome])
  
  # Get all unique states
  states <- sort(unique(outcome_data$State))
  
  # Pre-allocate result vectors
  hospitals <- character(length(states))
  names(hospitals) <- states
  
  # Loop over each state
  for (s in states) {
    state_data <- outcome_data[outcome_data$State == s, ]
    hospitals_s <- state_data[, 2]
    rates_s <- as.numeric(state_data[, col_num])
    
    valid <- !is.na(rates_s)
    hospitals_s <- hospitals_s[valid]
    rates_s <- rates_s[valid]
    
    if (length(rates_s) == 0) {
      hospitals[s] <- NA
      next
    }
    
    df <- data.frame(hospital = hospitals_s, rate = rates_s, stringsAsFactors = FALSE)
    df <- df[order(df$rate, df$hospital), ]
    
    if (num == "best") {
      hospitals[s] <- df$hospital[1]
    } else if (num == "worst") {
      hospitals[s] <- df$hospital[nrow(df)]
    } else if (is.numeric(num) && num > 0 && num <= nrow(df)) {
      hospitals[s] <- df$hospital[num]
    } else {
      hospitals[s] <- NA
    }
  }
  
  # Return data frame
  data.frame(hospital = hospitals, state = states, stringsAsFactors = FALSE)
}
