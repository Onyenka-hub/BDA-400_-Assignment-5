
# BDA400 Assignment 5
# Moving Average Convergence Divergence (MACD)

macd <- function(data, short_period, long_period, signal_period) {

  # Validate periods
  if (any(c(short_period, long_period, signal_period) <= 0) ||
      any(c(short_period, long_period, signal_period) !=
          as.integer(c(short_period, long_period, signal_period)))) {
    stop("All periods must be positive integers")
  }

  if (short_period >= long_period) {
    stop("Short period must be smaller than long period")
  }

  # Calculate short-term and long-term EMA
  short_ema <- ema(data, short_period)
  long_ema <- ema(data, long_period)

  # Calculate MACD line
  macd_line <- short_ema - long_ema

  # Calculate signal line
  valid_indices <- which(!is.na(macd_line))

  signal_line <- rep(NA_real_, length(data))

  if (length(valid_indices) >= signal_period) {

    first_valid <- valid_indices[1]

    signal_values <- ema(
      macd_line[valid_indices],
      signal_period
    )

    signal_line[valid_indices] <- signal_values
  }

  # Calculate histogram
  histogram <- macd_line - signal_line

  # Return results as a list
  result <- list(
    macd_line = macd_line,
    signal_line = signal_line,
    histogram = histogram
  )

  return(result)
}
