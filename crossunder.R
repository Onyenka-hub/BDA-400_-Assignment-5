# BDA400 Assignment 5
# Crossunder

crossunder <- function(fast, slow) {

  # Check that both vectors have the same length
  if (length(fast) != length(slow)) {
    stop("fast and slow must have the same length")
  }

  # Check that there are enough data points
  n <- length(fast)
  if (n < 2) {
    stop("Need at least 2 data points")
  }

  # Initialize the signal vector with NA
  signals <- rep(NA_character_, n)

  # Look for crossunders: fast crosses below slow
  for (i in 2:n) {
    if (!is.na(fast[i]) && !is.na(slow[i]) &&
        !is.na(fast[i - 1]) && !is.na(slow[i - 1])) {

      if (fast[i] < slow[i] && fast[i - 1] >= slow[i - 1]) {
        signals[i] <- "SELL"
      } else {
        signals[i] <- "HOLD"
      }
    }
  }

  return(signals)
}