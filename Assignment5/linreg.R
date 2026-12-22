# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# linreg.R  Linear Regression over the last part of a series
#
# Fits a straight line y = intercept + slope * x through the most
# recent values. x is just 1, 2, 3 and so on. A positive slope means
# the price has been going up over that window.
#   regressionSource  the values, for example closing prices
#   regressionLength  how many recent values to use
#   regressionOffset  how many of the newest values to skip
# Base R only. No packages.
# =====================================================================

linreg <- function(regressionSource, regressionLength, regressionOffset) {
  # Both have to be single whole numbers
  is_whole <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x == round(x)
  if (!is_whole(regressionLength) || regressionLength < 2) {
    stop("regressionLength must be a whole number, 2 or more")
  }
  if (!is_whole(regressionOffset) || regressionOffset < 0) {
    stop("regressionOffset must be a whole number, 0 or more")
  }

  # Calculate the total number of elements in the regressionSource
  n <- length(regressionSource)

  # Check if regressionLength is greater than the number of elements in regressionSource
  if (regressionLength > n) {
    stop("regressionLength cannot be greater than the number of elements in regressionSource")
  }

  # Check if regressionOffset is greater than or equal to regressionLength
  if (regressionOffset >= regressionLength) {
    stop("regressionOffset must be less than regressionLength")
  }

  # Calculate the starting index for the regressionSource
  start_index <- max(1, n - regressionLength + regressionOffset)

  # Calculate the ending index for the regressionSource
  end_index <- min(n, n - regressionOffset)

  # A line needs at least 2 points. With a big offset the pseudocode
  # window can shrink to 1 point, or the start can end up after the end.
  if (end_index - start_index + 1 < 2) {
    stop("The window has less than 2 points, so there's no line. Use a smaller regressionOffset.")
  }

  # Extract the relevant portion of regressionSource
  source_subset <- regressionSource[start_index:end_index]

  # Calculate the index values for the regression points
  index_values <- 1:length(source_subset)

  # Calculate the sum of index values and the sum of source_subset
  sum_index  <- sum(index_values)
  sum_source <- sum(source_subset)

  # Calculate the mean of index values and the mean of source_subset
  mean_index  <- sum_index / length(index_values)
  mean_source <- sum_source / length(source_subset)

  # Calculate the numerator and denominator for the linear regression formula
  numerator   <- sum((index_values - mean_index) * (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)

  # Calculate the slope and intercept of the linear regression line
  slope     <- numerator / denominator
  intercept <- mean_source - slope * mean_index

  # Calculate the predicted values for the regressionSource
  predicted_values <- slope * index_values + intercept

  # Return the slope, intercept, and predicted values as a list
  result <- list(slope = slope,
                 intercept = intercept,
                 predicted_values = predicted_values)
  return(result)
}

# Something I noticed while working it out. With the start and end
# index from the pseudocode the window has regressionLength + 1 points
# when the offset is 0. For example n = 9 and regressionLength = 5 uses
# points 4 to 9, which is 6 points. And each step of offset takes one
# point off both ends, so offset 1 gives regressionLength - 1 points.
# I kept it the way the pseudocode says. Starting one later would give
# exactly regressionLength points when the offset is 0.
# Because of that, an offset over about half the length leaves less
# than 2 points. For example linreg(1:10, 4, 2) only has point 8 left,
# so now it stops with a clear message instead of giving NaN.

# Example
# linreg(c(10, 12, 15, 20, 18, 22, 25, 24, 21), regressionLength = 5, regressionOffset = 0)
# uses 20 18 22 25 24 21, slope 0.7429, intercept 19.0667
