# BDA400 Assignment 5
# Linear Regression (linreg)

linreg <- function(regressionSource, regressionLength, regressionOffset) {

  # Calculate the total number of elements
  n <- length(regressionSource)

  # Check regressionLength
  if (regressionLength > n || regressionLength <= 1) {
    stop("regressionLength must be greater than 1 and cannot exceed the data length")
  }

  # Check regressionOffset
  if (regressionOffset < 0 || regressionOffset >= regressionLength) {
    stop("regressionOffset must be non-negative and less than regressionLength")
  }

  # Calculate starting and ending indexes
  start_index <- max(1, n - regressionLength + regressionOffset)
  end_index <- min(n, n - regressionOffset)

  # Extract the relevant portion
  source_subset <- regressionSource[start_index:end_index]

  # Calculate index values
  index_values <- seq_along(source_subset)

  # Calculate sums
  sum_index <- sum(index_values)
  sum_source <- sum(source_subset)

  # Calculate means
  mean_index <- mean(index_values)
  mean_source <- mean(source_subset)

  # Calculate numerator and denominator
  numerator <- sum((index_values - mean_index) *
                   (source_subset - mean_source))

  denominator <- sum((index_values - mean_index)^2)

  # Calculate slope and intercept
  slope <- numerator / denominator
  intercept <- mean_source - slope * mean_index

  # Calculate predicted values
  predicted_values <- intercept + slope * index_values

  # Return results
  result <- list(
    slope = slope,
    intercept = intercept,
    predicted_values = predicted_values
  )

  return(result)
}