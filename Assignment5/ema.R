# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# ema.R  Exponential Moving Average
#
# The EMA is like a moving average but newer prices count more. Each
# step moves the old EMA part of the way toward today's price. How far
# it moves is the multiplier 2 / (period + 1). So a short period reacts
# fast and a long period is smoother.
# Base R only. No packages.
# =====================================================================

ema <- function(data, period) {
  if (length(data) == 0) stop("data is empty")
  # period has to be one whole number like 3 or 20
  if (!is.numeric(period) || length(period) != 1 || is.na(period) ||
      period < 1 || period != round(period)) {
    stop("period must be a whole number, 1 or more")
  }

  # Calculate the multiplier for EMA
  multiplier <- 2 / (period + 1)

  # Initialize an empty array to store EMA values
  ema_values <- numeric(length(data))

  # Loop through the data array
  for (i in seq_along(data)) {
    if (i == 1) {
      # Calculate EMA for the first data point
      # There is no earlier EMA yet, so it starts at the first price
      ema_values[i] <- data[i]
    } else {
      # Calculate EMA for subsequent data points
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }

  return(ema_values)
}

# Note. Some packages like TTR start the EMA with the SMA of the first
# 'period' prices instead of the first price. The values are different
# at the start but they come together after a while. I followed the
# pseudocode and started at the first price.
# Also, one NA in the data makes every EMA after it NA too, because each
# value uses the one before. So take the NA days out first.

# Example from the instructions
# data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# ema(data, period = 3)
# 10.00 11.00 13.00 16.50 17.25 19.625 22.3125 23.15625 22.078125
