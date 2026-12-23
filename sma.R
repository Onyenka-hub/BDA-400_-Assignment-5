
# BDA400 Assignment 5
# Simple Moving Average (SMA)

sma <- function(data, period) {

  # Check if data length is less than period
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  # Check that period is valid
  if (period <= 0 || period != as.integer(period)) {
    stop("Period must be a positive integer")
  }

  # Initialize a vector to store SMA values
  sma_values <- numeric(length(data) - period + 1)

  # Calculate SMA for each window
  for (i in 1:(length(data) - period + 1)) {

    # Extract current window
    current_window <- data[i:(i + period - 1)]

    # Calculate average
    mean_value <- sum(current_window) / period

    # Store the result
    sma_values[i] <- mean_value
  }

  return(sma_values)
}
