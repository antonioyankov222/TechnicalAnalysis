# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# crossunder.R
#
# Finds the days where arr1 moves from above (or equal to) arr2 to
# below it. For example a short moving average dropping under a long
# one, which is a common sell signal.
# Following the pseudocode the first day is "None" and every other day
# is "True" or "False" as text.
# Base R only. No packages.
# =====================================================================

crossunder <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }
  # Empty in, empty out. Without this the line below would add a "None".
  if (length(arr1) == 0) return(character(0))

  # Initialize a vector to store the crossunder signals
  crossunder_signals <- character(length(arr1))
  crossunder_signals[1] <- "None"

  # Check for crossunder signals at each data point
  for (i in seq_along(arr1)[-1]) {
    if (isTRUE(arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1])) {
      crossunder_signals[i] <- "True"
    } else {
      crossunder_signals[i] <- "False"
    }
  }

  return(crossunder_signals)
}

# Example from the instructions
# arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
# crossunder(arr1, arr2)
# "None" for day 1, then "False" for the other 8 days, because arr1
# never drops under arr2
