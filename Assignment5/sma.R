# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# sma.R  Simple Moving Average
#
# The SMA is the plain average of the last 'period' values. Every value
# in the window counts the same. It smooths out the day to day noise so
# the trend is easier to see.
# Base R only. No packages.
# =====================================================================

sma <- function(data, period) {
  # period has to be one whole number like 3 or 20
  if (!is.numeric(period) || length(period) != 1 || is.na(period) ||
      period < 1 || period != round(period)) {
    stop("period must be a whole number, 1 or more")
  }

  # Check if the length of data is less than the specified period
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  # Initialize a vector to store the SMA values
  # There is one value for each full window, so length(data) - period + 1
  n_windows <- length(data) - period + 1
  sma_values <- numeric(n_windows)

  # Calculate SMA for each window of 'period' data points
  for (i in 1:n_windows) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }

  return(sma_values)
}

# Example from the instructions
# data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# sma(data, period = 3)
# 12.33 15.67 17.67 20.00 21.67 23.67 23.33
