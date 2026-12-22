# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# test_indicators.R
#
# Runs every indicator on the examples from the instructions and checks
# the answers. I worked the small examples out by hand first, and I also
# check each one against a second way of getting the same number.
# Base R only.
#
# How to run. Open this folder in RStudio (Session > Set Working
# Directory > To Source File Location) and click Source.
# =====================================================================

indicator_files <- c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
                     "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")
for (f in indicator_files) source(f)

# Small helpers for the checks
near <- function(a, b, tol = 1e-3) isTRUE(all.equal(a, b, tolerance = tol))
results <- c()
check <- function(label, ok) {
  ok <- isTRUE(ok)   # an NA counts as a FAIL
  results[label] <<- ok
  cat(sprintf("  %-50s %s\n", label, if (ok) "PASS" else "FAIL"))
}
gives_error <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
gives_warning <- function(expr) {
  warned <- FALSE
  withCallingHandlers(expr, warning = function(w) { warned <<- TRUE; invokeRestart("muffleWarning") })
  warned
}

data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# ---------------------------------------------------------------- SMA
cat("\nSMA, period 3\n")
sma_out <- sma(data, 3)
print(round(sma_out, 2))
check("sma matches my hand worked answer", near(sma_out, c(37, 47, 53, 60, 65, 71, 70) / 3))
check("sma matches a cumsum version", near(sma_out, (cumsum(data)[3:9] - c(0, cumsum(data)[1:6])) / 3))
check("sma stops when data is shorter than period", gives_error(sma(c(1, 2), 3)))

# ---------------------------------------------------------------- EMA
cat("\nEMA, period 3\n")
ema_out <- ema(data, 3)
print(round(ema_out, 4))
check("ema matches my hand worked answer",
      near(ema_out, c(10, 11, 13, 16.5, 17.25, 19.625, 22.3125, 23.15625, 22.078125)))
# Same formula written as a recursive filter from base R's stats package
m <- 2 / (3 + 1)
check("ema matches stats::filter recursive",
      near(ema_out, as.numeric(stats::filter(m * data, 1 - m, method = "recursive", init = data[1]))))

# ---------------------------------------------------------------- MACD
cat("\nMACD, 3 / 5 / 2\n")
macd_data <- c(100, 105, 110, 115, 120, 125, 130)
macd_out <- macd(macd_data, 3, 5, 2)
print(lapply(macd_out, round, 4))
check("macd line matches my hand worked answer",
      near(macd_out$macd_line, c(0, 0.8333, 1.8056, 2.6620, 3.3372, 3.8394, 4.2002)))
check("signal line matches my hand worked answer",
      near(macd_out$signal_line, c(0, 0.5556, 1.3889, 2.2377, 2.9707, 3.5498, 3.9834)))
check("histogram is macd line minus signal line",
      near(macd_out$histogram, macd_out$macd_line - macd_out$signal_line))
check("macd line is short ema minus long ema",
      near(macd_out$macd_line, ema(macd_data, 3) - ema(macd_data, 5)))

# ---------------------------------------------------------------- stdev
cat("\nStandard deviation\n")
sd_out <- stdev(data)
print(sd_out)
check("stdev matches my hand worked answer", near(sd_out, 4.946629))
check("stdev equals sd() times sqrt((n - 1) / n)", near(sd_out, sd(data) * sqrt(8 / 9)))

# ---------------------------------------------------------------- linreg
cat("\nLinear regression, length 5, offset 0\n")
lr_out <- linreg(data, 5, 0)
print(lr_out)
# lm() on the same points should give the same line
pts <- data[4:9]
fit <- lm(pts ~ seq_along(pts))
check("linreg slope matches lm()", near(lr_out$slope, unname(coef(fit)[2])))
check("linreg intercept matches lm()", near(lr_out$intercept, unname(coef(fit)[1])))
check("linreg predicted values match lm()", near(lr_out$predicted_values, unname(fitted(fit))))
check("linreg stops when length is too long", gives_error(linreg(data, 10, 0)))
check("linreg stops when offset >= length", gives_error(linreg(data, 5, 5)))

# ---------------------------------------------------------------- RSI
cat("\nRSI, period 5\n")
rsi_data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
rsi_out <- rsi(rsi_data, 5)
print(round(rsi_out, 2))
check("rsi matches my hand worked answer",
      near(rsi_out[6:10], c(50.53, 68.93, 71.84, 78.21, 66.86)))
check("first 5 rsi values are NA", all(is.na(rsi_out[1:5])))
check("rsi is 100 when prices only go up", all(rsi(1:10, 3)[4:10] == 100))
check("rsi stays between 0 and 100", all(rsi_out >= 0 & rsi_out <= 100, na.rm = TRUE))
check("rsi warns when data is too short", gives_warning(rsi(rsi_data, 14)))
check("and it gives all NA", all(is.na(suppressWarnings(rsi(rsi_data, 14)))))

# ---------------------------------------------------------------- StochRSI
cat("\nStochastic RSI, the example from the instructions (period 14)\n")
st14 <- suppressWarnings(stoch_rsi(rsi_data, 14, 3, 3))
print(st14)
check("period 14 on 10 values gives NA and no crash",
      length(st14$k_line) == 8 && length(st14$d_line) == 6 && all(is.na(unlist(st14))))

cat("\nStochastic RSI, period 3 so there is enough data\n")
st3 <- stoch_rsi(rsi_data, 3, 3, 3)
print(lapply(st3, round, 4))
check("k line matches my hand worked answer",
      near(st3$k_line[4:8], c(0.4901, 0.3696, 0.4543, 0.7547, 0.6511)))
check("d line matches my hand worked answer",
      near(st3$d_line[4:6], c(0.4380, 0.5262, 0.6200)))
kd <- c(st3$k_line, st3$d_line)
check("k and d stay between 0 and 1",
      sum(!is.na(kd)) == 8 && all(kd >= 0 & kd <= 1, na.rm = TRUE))

# ---------------------------------------------------------------- crossover / crossunder
arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)

cat("\nCrossover\n")
co <- crossover(arr1, arr2)
print(co)
check("crossover finds the Up on day 4", identical(co, c("None", "None", "None", "Up", rep("None", 5))))
check("swapping the arrays turns it into a Down",
      identical(crossover(arr2, arr1), c("None", "None", "None", "Down", rep("None", 5))))
check("crossover stops when lengths differ", gives_error(crossover(1:3, 1:4)))

cat("\nCrossunder\n")
cu <- crossunder(arr1, arr2)
print(cu)
check("crossunder is all False for the example", identical(cu, c("None", rep("False", 8))))
check("swapping the arrays gives True on day 4",
      identical(crossunder(arr2, arr1), c("None", "False", "False", "True", rep("False", 5))))
check("crossunder stops when lengths differ", gives_error(crossunder(1:3, 1:4)))

cat("\n", sum(results), "of", length(results), "checks passed\n")
# Stop with an error if anything failed, so it can't be missed
if (!all(results)) stop("Some checks failed: ", paste(names(results)[!results], collapse = ", "))
