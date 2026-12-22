# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# stoch_rsi.R  Stochastic RSI
#
# Takes the RSI and squeezes it between 0 and 1.
#   StochRSI = (RSI - lowest RSI) / (highest RSI - lowest RSI)
# Near 0 means oversold and near 1 means overbought.
# %K is the StochRSI smoothed with an SMA of k_period.
# %D is an SMA of %K with d_period, usually 3.
# Base R only. It uses my rsi() and sma() functions.
# =====================================================================

# This needs the working directory to be the Assignment5 folder
if (!exists("rsi")) source("rsi.R")
if (!exists("sma")) source("sma.R")

# The first four arguments are the same as the template. lookback is an
# extra one I added, and it's NULL unless you give it, so a normal call
# like stoch_rsi(data, 14, 3, 3) works the pseudocode way.
stoch_rsi <- function(data, period, k_period, d_period, lookback = NULL) {
  # %K loses k_period - 1 values and %D loses d_period - 1 more,
  # so there has to be enough data for both
  k_length <- length(data) - k_period + 1
  d_length <- k_length - d_period + 1
  if (d_length < 1) {
    stop("Not enough data for k_period and d_period. Need at least ",
         k_period + d_period - 1, " values.")
  }
  if (!is.null(lookback) && (!is.numeric(lookback) || length(lookback) != 1 ||
                             is.na(lookback) || lookback < 1 || lookback != round(lookback))) {
    stop("lookback must be a whole number, 1 or more")
  }

  # Calculate the RSI
  rsi_values <- rsi(data, period)

  if (all(is.na(rsi_values))) {
    warning("RSI is all NA, so StochRSI can't be worked out. Use more data or a shorter period.")
    # Still give back the normal lengths, just full of NA
    return(list(k_line = rep(NA_real_, k_length), d_line = rep(NA_real_, d_length)))
  }

  # Calculate the StochRSI
  if (is.null(lookback)) {
    # The pseudocode way. Lowest and highest RSI over the whole series.
    # na.rm = TRUE because the first 'period' RSI values are NA.
    min_rsi <- min(rsi_values, na.rm = TRUE)
    max_rsi <- max(rsi_values, na.rm = TRUE)
    if (max_rsi > min_rsi) {
      k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)
    } else {
      # Every RSI is the same, so there's no range and dividing would
      # give NaN. I put those days in the middle at 0.5.
      k_values <- ifelse(is.na(rsi_values), NA_real_, 0.5)
    }
  } else {
    # My extra option. The description says the lowest and highest RSI
    # are taken over a set period, usually 14. So with lookback = 14 the
    # range is the last 14 RSI values for each day, which is how trading
    # sites show it.
    k_values <- rep(NA_real_, length(rsi_values))
    for (i in seq_along(rsi_values)) {
      if (i >= lookback) {
        window <- rsi_values[(i - lookback + 1):i]
        if (!any(is.na(window))) {
          lo <- min(window)
          hi <- max(window)
          k_values[i] <- if (hi > lo) (rsi_values[i] - lo) / (hi - lo) else 0.5
        }
      }
    }
  }

  # Calculate the %K line (StochRSI)
  k_line <- sma(k_values, k_period)

  # Calculate the %D line (3-day simple moving average of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}

# Note. Like sma(), %K is shorter than the data by k_period - 1 and %D
# is shorter again by d_period - 1. The windows that include the NA
# RSI days at the start come out as NA.

# Example from the instructions
# data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
# stoch_rsi(data, period = 14, k_period = 3, d_period = 3)
# 10 values isn't enough for a 14 day RSI, so this gives a warning and
# K and D come back full of NA.
# stoch_rsi(data, period = 3, k_period = 3, d_period = 3) works.
