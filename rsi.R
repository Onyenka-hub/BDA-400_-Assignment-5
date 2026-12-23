# BDA400 Assignment 5
# Relative Strength Index (RSI)

rsi <- function(data, period) {

  # Check that period is a positive integer
  if (period <= 0 || period != as.integer(period)) {
    stop("Period must be a positive integer")
  }

  # Check that enough data is available
  if (length(data) <= period) {
    stop("Data length must be greater than period")
  }

  # Calculate the differences between consecutive data points
  diff_values <- diff(data)

  # Initialize two vectors to store gains and losses
  gains <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))

  # Calculate gains and losses
  for (i in 1:length(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
    } else {
      losses[i] <- abs(diff_values[i])
    }
  }

  # Calculate the initial average gains and losses
  average_gain <- mean(gains[1:period])
  average_loss <- mean(losses[1:period])

  # Initialize the RSI vector with NA values
  rsi_values <- rep(NA_real_, length(data))

  # Calculate the first RSI value
  if (average_loss == 0) {
    rsi_values[period + 1] <- 100
  } else {
    relative_strength <- average_gain / average_loss
    rsi_values[period + 1] <-
      100 - (100 / (1 + relative_strength))
  }

  # Calculate RSI values using Wilder's smoothing method
  if (length(diff_values) > period) {
    for (i in (period + 1):length(diff_values)) {

      average_gain <-
        ((average_gain * (period - 1)) + gains[i]) / period

      average_loss <-
        ((average_loss * (period - 1)) + losses[i]) / period

      if (average_loss == 0) {
        rsi_values[i + 1] <- 100
      } else {
        relative_strength <- average_gain / average_loss
        rsi_values[i + 1] <-
          100 - (100 / (1 + relative_strength))
      }
    }
  }

  return(rsi_values)
}