# =====================================================================
# BDA400 Assignment 5. Antonio Yankov
# run_indicators.R
#
# Uses my indicator functions on the real prices from Assignment 2.
# For each stock in my portfolio it
#   1. makes a data frame with the prices and every indicator
#   2. applies my trading rules to get Buy, Sell or Hold for each day
#   3. filters the days that matter, like signals and RSI extremes
#   4. saves a CSV and one chart with three panels in the output folder
#   5. tries the filters for time period, time frame and price source
# Base R only. No packages.
#
# How to run. Run Assignment2/run_analysis.R first so the prices are
# saved in Assignment2/data. Then open this folder in RStudio, set the
# working directory to this file's folder and click Source. If running
# Assignment 2 moved the working directory, set it back to this folder.
# =====================================================================

indicator_files <- c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
                     "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")
for (f in indicator_files) source(f)

a2_folder <- file.path("..", "Assignment2")
data_dir  <- file.path(a2_folder, "data")
out_dir   <- "output"
if (!dir.exists(out_dir)) dir.create(out_dir)

symbols <- trimws(readLines(file.path(a2_folder, "portfolio.txt"), warn = FALSE))
symbols <- symbols[symbols != ""]

# Settings for the filters. The defaults use every day, daily bars and
# the close. Change them to run everything on a different slice.
start_date   <- NA          # like "2026-06-01". NA means from the first day
end_date     <- NA          # like "2026-11-30". NA means up to the last day
time_frame   <- "daily"     # "daily" or "weekly"
price_source <- "Close"     # "Close", "Open", "High" or "Low"

# ---------------------------------------------------------------------
# Small helpers
# ---------------------------------------------------------------------

# sma() gives a shorter vector than the data. This puts NA at the front
# so it lines up with the dates again.
pad <- function(values, n) c(rep(NA, n - length(values)), values)

# Runs a function over a moving window, for example a 20 day stdev
rolling <- function(x, window, fun) {
  out <- rep(NA_real_, length(x))
  if (length(x) >= window) {
    for (i in window:length(x)) out[i] <- fun(x[(i - window + 1):i])
  }
  out
}

# Reads one stock's prices from Assignment 2
load_prices <- function(sym) {
  csv_file <- file.path(data_dir, paste0(sym, ".csv"))
  if (!file.exists(csv_file)) return(NULL)
  df <- read.csv(csv_file)
  df$Date <- as.Date(df$Date)
  df <- df[!is.na(df$Close), c("Date", "Open", "High", "Low", "Close", "Volume")]
  # Oldest day first. Every indicator needs the days in order.
  df <- df[order(df$Date), ]
  rownames(df) <- NULL
  df
}

# The time period and time frame filters
#   from, to  only keep the days between these dates
#   frame     "daily" keeps each day, "weekly" makes one row per week
# The dates get cut first and then the weeks are made, so a week can't
# use days from after the end date.
filter_prices <- function(df, from = NA, to = NA, frame = "daily") {
  if (!is.na(from)) df <- df[df$Date >= as.Date(from), ]
  if (!is.na(to))   df <- df[df$Date <= as.Date(to), ]
  if (frame == "weekly") {
    # The Monday of each week is the group. Each week keeps its first
    # open, highest high, lowest low, last close and total volume.
    monday <- df$Date - (as.integer(format(df$Date, "%u")) - 1)
    rows <- split(seq_len(nrow(df)), monday)
    df <- data.frame(
      Date   = as.Date(sapply(rows, function(r) df$Date[max(r)]), origin = "1970-01-01"),
      Open   = sapply(rows, function(r) df$Open[min(r)]),
      High   = sapply(rows, function(r) max(df$High[r])),
      Low    = sapply(rows, function(r) min(df$Low[r])),
      Close  = sapply(rows, function(r) df$Close[max(r)]),
      Volume = sapply(rows, function(r) sum(df$Volume[r])))
  } else if (frame != "daily") {
    stop("frame must be daily or weekly")
  }
  rownames(df) <- NULL
  df
}


# ---------------------------------------------------------------------
# Step 1. One data frame per stock with all the indicators
# price is the price source the indicators use
# ---------------------------------------------------------------------
add_indicators <- function(df, price = "Close") {
  n <- nrow(df)
  close <- df[[price]]

  df$SMA_20 <- pad(sma(close, 20), n)
  df$SMA_50 <- pad(sma(close, 50), n)
  df$EMA_20 <- ema(close, 20)

  m <- macd(close, 12, 26, 9)
  df$MACD        <- m$macd_line
  df$MACD_Signal <- m$signal_line
  df$MACD_Hist   <- m$histogram

  # How much the price moved around over the last 20 days
  df$Volatility_20 <- rolling(close, 20, stdev)
  # Slope of the best fit line over the last 20 days. Dollars per day.
  df$Trend_20 <- rolling(close, 20, function(w) linreg(w, 20, 0)$slope)

  df$RSI_14 <- rsi(close, 14)
  st <- stoch_rsi(close, 14, 3, 3, lookback = 14)
  df$StochRSI_K <- pad(st$k_line, n)
  df$StochRSI_D <- pad(st$d_line, n)

  df$MA_Cross   <- crossover(df$SMA_20, df$SMA_50)          # Up, Down or None
  df$MACD_Cross <- crossover(df$MACD, df$MACD_Signal)       # Up, Down or None
  df$MACD_Under <- crossunder(df$MACD, df$MACD_Signal)      # True or False
  df
}

# ---------------------------------------------------------------------
# Step 2. My trading rules
#   Buy  when SMA 20 crosses above SMA 50
#        or MACD crosses above its signal line while RSI is under 40
#   Sell when SMA 20 crosses below SMA 50
#        or MACD crosses below its signal line while RSI is over 60
#   Hold every other day
# The RSI part is there so a MACD cross only counts after the price has
# already been falling for a while (for a buy) or rising for a while
# (for a sell). RSI only measures momentum. A low RSI doesn't mean the
# stock is cheap.
# If a Buy and a Sell ever land on the same day, Sell wins because it's
# set last. I checked and that never happened with my five stocks.
# ---------------------------------------------------------------------
add_signals <- function(df) {
  rsi_ok <- !is.na(df$RSI_14)
  buy  <- df$MA_Cross == "Up" |
          (df$MACD_Cross == "Up" & rsi_ok & df$RSI_14 < 40)
  sell <- df$MA_Cross == "Down" |
          (df$MACD_Under == "True" & rsi_ok & df$RSI_14 > 60)

  df$Signal <- "Hold"
  df$Signal[buy]  <- "Buy"
  df$Signal[sell] <- "Sell"

  df$RSI_Zone <- ifelse(is.na(df$RSI_14), NA,
                 ifelse(df$RSI_14 > 70, "Overbought",
                 ifelse(df$RSI_14 < 30, "Oversold", "Normal")))
  df
}

# ---------------------------------------------------------------------
# Load each stock and build its data frame
# ---------------------------------------------------------------------
stock_frames <- list()
for (sym in symbols) {
  df <- load_prices(sym)
  if (is.null(df)) {
    message(sym, ": no saved prices in ", data_dir, ". Run Assignment2/run_analysis.R first.")
    next
  }
  df <- filter_prices(df, from = start_date, to = end_date, frame = time_frame)

  if (nrow(df) < 50) {
    message(sym, ": only ", nrow(df), " rows, not enough for the 50 bar SMA. Skipped.")
    next
  }

  df <- add_signals(add_indicators(df, price_source))
  stock_frames[[sym]] <- df

  # Also keep each one as its own data frame, like AAPL or SHOP_TO,
  # so I can open it with View() in RStudio
  assign(gsub(".", "_", sym, fixed = TRUE), df)
}
if (length(stock_frames) == 0) stop("No price data found. Run Assignment2/run_analysis.R first.")

# ---------------------------------------------------------------------
# Step 3. Filters
# ---------------------------------------------------------------------
show_cols <- c("Date", "Close", "SMA_20", "SMA_50", "RSI_14", "MACD_Hist", "Signal")

for (sym in names(stock_frames)) {
  df <- stock_frames[[sym]]
  cat("\n==============================", sym, "==============================\n")

  last <- df[nrow(df), ]
  cat("Last day", format(last$Date), " close", round(last$Close, 2),
      " RSI", round(last$RSI_14, 1), " MACD hist", round(last$MACD_Hist, 3),
      " 20 day trend", round(last$Trend_20, 3), "per day\n")

  # Filter 1. Every Buy or Sell day
  signals <- df[df$Signal != "Hold", show_cols]
  cat("\nBuy and Sell days\n")
  if (nrow(signals) > 0) print(signals, row.names = FALSE, digits = 4) else cat("  none\n")

  # Filter 2. Days where RSI was overbought or oversold
  extremes <- df[!is.na(df$RSI_Zone) & df$RSI_Zone != "Normal", c("Date", "Close", "RSI_14", "RSI_Zone")]
  cat("\nRSI over 70 or under 30:", nrow(extremes), "days\n")
  if (nrow(extremes) > 0) print(head(extremes, 10), row.names = FALSE, digits = 4)

  # Filter 3. The last 10 trading days
  cat("\nLast 10 trading days\n")
  print(tail(df[, c("Date", "Close", "EMA_20", "RSI_14", "StochRSI_K", "Volatility_20", "Signal")], 10),
        row.names = FALSE, digits = 4)

  # Save the whole data frame
  write.csv(df, file.path(out_dir, paste0(sym, "_indicators.csv")), row.names = FALSE)
}

# ---------------------------------------------------------------------
# Step 4. One summary table for the whole portfolio
# ---------------------------------------------------------------------
summary_rows <- lapply(names(stock_frames), function(sym) {
  df <- stock_frames[[sym]]
  last <- df[nrow(df), ]
  sig_days <- df[df$Signal != "Hold", ]
  last_sig <- if (nrow(sig_days) > 0) sig_days[nrow(sig_days), ] else NULL

  data.frame(
    Symbol           = sym,
    Last_Close       = round(last$Close, 2),
    RSI_14           = round(last$RSI_14, 1),
    MACD_Hist        = round(last$MACD_Hist, 3),
    Trend_20         = round(last$Trend_20, 3),
    Volatility_20    = round(last$Volatility_20, 2),
    Buys             = sum(df$Signal == "Buy"),
    Sells            = sum(df$Signal == "Sell"),
    Last_Signal      = if (is.null(last_sig)) "none" else paste(last_sig$Signal, format(last_sig$Date)),
    stringsAsFactors = FALSE
  )
})
portfolio_signals <- do.call(rbind, summary_rows)
cat("\n\nPortfolio summary\n")
print(portfolio_signals, row.names = FALSE)
write.csv(portfolio_signals, file.path(out_dir, "portfolio_signals.csv"), row.names = FALSE)


# ---------------------------------------------------------------------
# Charts with base R graphics. Price with the two SMAs and the signals
# on top, RSI and MACD underneath.
# ---------------------------------------------------------------------
plot_stock <- function(df, sym, price = "Close") {
  old <- par(mfrow = c(3, 1), mar = c(2.5, 4.5, 2.5, 1), cex.axis = 1.2, cex.lab = 1.2, cex.main = 1.4)
  on.exit(par(old))

  p <- df[[price]]
  plot(df$Date, p, type = "l", lwd = 1.5, main = paste(sym, "price, SMA 20 and SMA 50"),
       xlab = "", ylab = price)
  lines(df$Date, df$SMA_20, col = "blue", lwd = 1.5)
  lines(df$Date, df$SMA_50, col = "orange", lwd = 1.5)
  b <- df$Signal == "Buy";  s <- df$Signal == "Sell"
  points(df$Date[b], p[b], pch = 24, bg = "green3", cex = 1.4)
  points(df$Date[s], p[s], pch = 25, bg = "red", cex = 1.4)
  legend("topleft", c(price, "SMA 20", "SMA 50", "Buy", "Sell"),
         col = c("black", "blue", "orange", "black", "black"), lty = c(1, 1, 1, NA, NA),
         pch = c(NA, NA, NA, 24, 25), pt.bg = c(NA, NA, NA, "green3", "red"), lwd = 2, bty = "n", cex = 1.3)

  plot(df$Date, df$RSI_14, type = "l", col = "purple", lwd = 1.5, ylim = c(0, 100), main = "RSI 14",
       xlab = "", ylab = "RSI")
  abline(h = c(30, 70), lty = 2, col = "grey40")

  plot(df$Date, df$MACD, type = "l", col = "blue", lwd = 1.5, main = "MACD 12 / 26 / 9", xlab = "", ylab = "MACD",
       ylim = range(c(df$MACD, df$MACD_Signal, df$MACD_Hist), na.rm = TRUE))
  lines(df$Date, df$MACD_Signal, col = "red", lwd = 1.5)
  segments(df$Date, 0, df$Date, df$MACD_Hist, col = ifelse(df$MACD_Hist >= 0, "darkgreen", "darkred"))
  abline(h = 0, col = "grey40")
  legend("topleft", c("MACD", "Signal line"), col = c("blue", "red"), lty = 1, lwd = 2, bty = "n", cex = 1.3)
}

for (sym in names(stock_frames)) {
  plot_stock(stock_frames[[sym]], sym, price_source)   # shows in the RStudio Plots pane
  png(file.path(out_dir, paste0(sym, "_indicators.png")), width = 1000, height = 900)
  plot_stock(stock_frames[[sym]], sym, price_source)
  dev.off()
}

cat("\nSaved the CSV files and charts in the", out_dir, "folder.\n")

# ---------------------------------------------------------------------
# Step 5. Trying the other filters on the first stock
# The main run above used every day, daily bars and the close. Here I
# change each filter to show they work. Nothing here is saved.
# ---------------------------------------------------------------------
first <- names(stock_frames)[1]
prices <- load_prices(first)
cat("\n\nTrying the other filters on", first, "\n")

# Time frame. Weekly bars, so each row is one week and SMA 20 is 20 weeks
wk <- add_signals(add_indicators(filter_prices(prices, frame = "weekly")))
cat("\nWeekly bars:", nrow(wk), "weeks. The last 6 weeks\n")
print(tail(wk[, c("Date", "Close", "SMA_20", "RSI_14", "MACD_Hist", "Signal")], 6),
      row.names = FALSE, digits = 4)

# Time period and price source. Only June 1 to November 30 and the
# indicators use the open instead of the close
jn <- filter_prices(prices, from = "2026-06-01", to = "2026-11-30")
jn <- add_signals(add_indicators(jn, "Open"))
cat("\nJune 1 to November 30 using the Open price:", nrow(jn), "days\n")
jn_sig <- jn[jn$Signal != "Hold", c("Date", "Open", "SMA_20", "SMA_50", "RSI_14", "Signal")]
if (nrow(jn_sig) > 0) print(jn_sig, row.names = FALSE, digits = 4) else cat("  no Buy or Sell days\n")
