# BDA400 Assignment 5
# Stochastic RSI (StochRSI)

stochrsi <- function(data, period = 14, rsi_period = 14) {

  # Check that periods are positive integers
  if (period <= 0 || period != as.integer(period)) {
    stop("Period must be a positive integer")
  }
  if (rsi_period <= 0 || rsi_period != as.integer(rsi_period)) {
    stop("RSI period must be a positive integer")
  }

  # Calculate RSI using the existing rsi() function
  rsi_values <- rsi(data, rsi_period)

  # Initialize the StochRSI vector with NA values
  n <- length(rsi_values)
  stoch_values <- rep(NA_real_, n)

  # Calculate StochRSI for each window of 'period' RSI values
  if (n >= period) {
    for (i in period:n) {

      window <- rsi_values[(i - period + 1):i]

      rsi_lowest  <- min(window, na.rm = TRUE)
      rsi_highest <- max(window, na.rm = TRUE)

      if (is.finite(rsi_lowest) && is.finite(rsi_highest)) {
        if (rsi_highest == rsi_lowest) {
          stoch_values[i] <- 0
        } else {
          stoch_values[i] <-
            (rsi_values[i] - rsi_lowest) /
            (rsi_highest - rsi_lowest)
        }
      }
    }
  }

  return(stoch_values)
}