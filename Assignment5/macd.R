# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# macd.R  Moving Average Convergence Divergence
#
# MACD line   = short EMA minus long EMA
# Signal line = EMA of the MACD line
# Histogram   = MACD line minus signal line
# When the MACD line is above zero the short term trend is stronger
# than the long term one. A MACD line crossing above its signal line is
# often read as a buy signal and crossing below as a sell signal.
# Base R only. It uses my ema() function from ema.R.
# =====================================================================

# This needs the working directory to be the Assignment5 folder
if (!exists("ema")) source("ema.R")

macd <- function(data, short_period, long_period, signal_period) {
  # ema() below checks that each period is a whole number, 1 or more
  if (short_period >= long_period) {
    stop("short_period should be smaller than long_period")
  }

  # Calculate the short-term and long-term exponential moving averages (EMA)
  short_ema <- ema(data, short_period)
  long_ema  <- ema(data, long_period)

  # Calculate the MACD line
  macd_line <- short_ema - long_ema

  # Calculate the signal line (EMA of the MACD line)
  signal_line <- ema(macd_line, signal_period)

  # Calculate the histogram (the difference between the MACD line and the signal line)
  histogram <- macd_line - signal_line

  # Return the MACD line, signal line, and histogram as a list
  result <- list(macd_line = macd_line,
                 signal_line = signal_line,
                 histogram = histogram)
  return(result)
}

# Example from the instructions
# data <- c(100, 105, 110, 115, 120, 125, 130)
# macd(data, short_period = 3, long_period = 5, signal_period = 2)
