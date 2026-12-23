
# BDA400 Assignment 5
# Exponential Moving Average (EMA)

ema <- function(data, period) {

  # Validate period
  if (period <= 0 || period != as.integer(period)) {
    stop("Period must be a positive integer")
  }

  if (length(data) < period) {
    stop("Data length must be greater than or equal to period")
  }

  # Calculate the smoothing factor
  multiplier <- 2 / (period + 1)

  # Initialize EMA vector
  ema_values <- rep(NA, length(data))

  # Calculate initial EMA using SMA
  ema_values[period] <- mean(data[1:period])

  # Calculate subsequent EMA values
  for (i in (period + 1):length(data)) {

    ema_values[i] <- 
      (data[i] - ema_values[i - 1]) * multiplier +
      ema_values[i - 1]
  }

  return(ema_values)
}
