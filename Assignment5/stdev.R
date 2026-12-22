# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# stdev.R  Standard Deviation
#
# Shows how spread out the values are around the mean. A bigger number
# means the price jumps around more.
# This is the population formula from the instructions, so it divides
# by n. R's own sd() divides by n - 1, so sd() gives a slightly bigger
# number. stdev(x) equals sd(x) * sqrt((n - 1) / n).
# Base R only. No packages.
# =====================================================================

stdev <- function(data) {
  n <- length(data)
  if (n == 0) stop("data is empty")

  # Calculate the mean of the data
  mean_value <- sum(data) / n

  # Calculate the differences between the data points and the mean
  # (R does this for every element at once, no loop needed)
  diff_values <- data - mean_value

  # Calculate the squared differences
  squared_diff <- diff_values * diff_values

  # Calculate the variance (mean of squared differences)
  variance <- sum(squared_diff) / length(squared_diff)

  # Calculate the standard deviation (square root of the variance)
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}

# Example from the instructions
# data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# stdev(data)
# 4.9466