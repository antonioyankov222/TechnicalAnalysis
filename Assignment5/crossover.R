# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# crossover.R
#
# Finds the days where arr1 moves from below (or equal to) arr2 to
# above it. For example a short moving average crossing above a long
# one, which is a common buy signal.
# Following the pseudocode it gives back text for each day.
#   "Up"    arr1 crossed above arr2 that day
#   "Down"  arr1 crossed below arr2 that day
#   "None"  no cross
# Base R only. No packages.
# =====================================================================

crossover <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }
  # Empty in, empty out. Without this the line below would add a "None".
  if (length(arr1) == 0) return(character(0))

  # Initialize a vector to store the crossover signals
  crossover_signals <- character(length(arr1))
  crossover_signals[1] <- "None"

  # Check for crossovers at each data point
  # isTRUE() means a day with an NA, like the start of a moving
  # average, just counts as "None" instead of crashing the if().
  for (i in seq_along(arr1)[-1]) {
    if (isTRUE(arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1])) {
      crossover_signals[i] <- "Up"
    } else if (isTRUE(arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1])) {
      crossover_signals[i] <- "Down"
    } else {
      crossover_signals[i] <- "None"
    }
  }

  return(crossover_signals)
}

# Example from the instructions
# arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
# crossover(arr1, arr2)
# "None" "None" "None" "Up" "None" "None" "None" "None" "None"
