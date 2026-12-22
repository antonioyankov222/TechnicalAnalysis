# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# rsi.R  Relative Strength Index
#
# RSI compares the size of recent up days to recent down days and
# turns it into a number from 0 to 100.
#   RS  = average gain / average loss
#   RSI = 100 - 100 / (1 + RS)
# Over 70 is usually called overbought and under 30 oversold.
# The averages use Wilder's smoothing, so each new day only moves the
# average by 1 / period.
# Base R only. No packages.
# =====================================================================

rsi <- function(data, period) {
  # period has to be one whole number like 5 or 14
  if (!is.numeric(period) || length(period) != 1 || is.na(period) ||
      period < 1 || period != round(period)) {
    stop("period must be a whole number, 1 or more")
  }
  # One missing price would break the gains and losses, so stop early
  if (anyNA(data)) stop("data has NA values. Take them out first.")

  n <- length(data)

  # Initialize the RSI vector with NA values
  # The first 'period' days have no RSI because there isn't enough data
  rsi_values <- rep(NA_real_, n)

  if (n <= period) {
    warning("Not enough data for this period. RSI needs more than ", period, " values.")
    return(rsi_values)
  }

  # Calculate the differences between consecutive data points
  diff_values <- data[-1] - data[-n]

  # Initialize two vectors to store the gains and losses
  # I start them at 0 and not empty. If they start empty, R fills the
  # days that never get set with NA and then mean() gives NA.
  gains  <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))

  # Calculate gains and losses
  for (i in seq_along(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
    } else {
      losses[i] <- abs(diff_values[i])
    }
  }

  # Calculate the average gains and average losses for the first 'period' data points
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period

  # Calculate RSI values using the Wilder's smoothing method
  for (i in (period + 1):n) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period

    if (avg_gain == 0 && avg_loss == 0) {
      # The price didn't move at all. That's not overbought or
      # oversold, so I put it right in the middle at 50.
      rsi_values[i] <- 50
    } else if (avg_loss == 0) {
      # No losses at all means RS is infinite, so RSI is 100
      rsi_values[i] <- 100
    } else {
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }

  return(rsi_values)
}

# Something I noticed. The pseudocode's first loop step (i = period + 1)
# smooths in gains[period] again, even though it was already in the
# starting average. Most packages, like TTR, use the starting average
# for that first RSI value. So my first few values are a little
# different from TTR, but they get closer every day and end up the
# same. I show this in test_indicators.R. I kept the pseudocode version
# so the test file matches.

# Example from the instructions
# data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
# rsi(data, period = 5)
