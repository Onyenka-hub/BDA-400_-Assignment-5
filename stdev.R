
# BDA400 Assignment 5
# Standard Deviation (stdev)

stdev <- function(data) {

  # Calculate the mean of the data
  mean_value <- sum(data) / length(data)

  # Calculate the differences between data points and the mean
  diff_values <- data - mean_value

  # Calculate the squared differences
  squared_diff <- diff_values * diff_values

  # Calculate the variance
  variance <- sum(squared_diff) / length(squared_diff)

  # Calculate the standard deviation
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}