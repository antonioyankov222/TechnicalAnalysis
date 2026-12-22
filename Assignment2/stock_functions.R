# =====================================================================
# BDA400 Assignment 2. Technical Analysis using R, Preliminary Stage
# Antonio Yankov
# stock_functions.R
#
# All my functions for this stage live in this file.
#   read_portfolio()        reads the symbols from portfolio.txt
#   load_stock_data()       downloads the prices for every symbol
#   get_mode()              mode of a number vector
#   calculate_statistics()  moving averages, mean, mode, median and sd
#   display_...()           print the data and stats in the console
#   plot_...()              the charts
# run_analysis.R loads this file with source() and runs everything.
# =====================================================================

library(quantmod)   # getSymbols() downloads prices from Yahoo Finance
library(TTR)        # SMA() works out simple moving averages


# ---------------------------------------------------------------------
# read_portfolio()
# Reads portfolio.txt and gives back the stock symbols. It skips blank
# lines and spaces so a messy file still works.
# ---------------------------------------------------------------------
read_portfolio <- function(file = "portfolio.txt") {
  if (!file.exists(file)) {
    stop("Can't find ", file, ". Check the working directory with getwd().")
  }
  lines <- trimws(readLines(file, warn = FALSE))
  symbols <- toupper(lines[lines != ""])
  unique(symbols)
}


# ---------------------------------------------------------------------
# load_stock_data()
# Reads portfolio.txt and downloads the daily prices for each symbol
# with quantmod. Each stock ends up as its own data frame, and all of
# them go in one named list, so stocks$AAPL is Apple's data frame.
#
# It also saves a CSV copy of each stock in the data folder. The next
# time it runs it uses the saved copy, so it works without internet and
# the numbers in my report don't change. Set use_saved = FALSE to
# download fresh data.
# ---------------------------------------------------------------------
load_stock_data <- function(portfolio_file = "portfolio.txt",
                            from = "2025-12-01",
                            to = "2026-12-01",
                            data_dir = "data",
                            use_saved = TRUE) {
  symbols <- read_portfolio(portfolio_file)
  if (!dir.exists(data_dir)) dir.create(data_dir)

  stocks <- list()

  for (sym in symbols) {
    csv_file <- file.path(data_dir, paste0(sym, ".csv"))

    if (use_saved && file.exists(csv_file)) {
      df <- read.csv(csv_file)
      df$Date <- as.Date(df$Date)
      message(sym, ": loaded the saved copy from ", csv_file)
    } else {
      # tryCatch so one bad symbol doesn't stop the whole portfolio
      prices <- tryCatch(
        getSymbols(sym, src = "yahoo", from = from, to = to,
                   auto.assign = FALSE),
        error = function(e) {
          message(sym, ": download failed. ", conditionMessage(e))
          NULL
        }
      )
      if (is.null(prices)) next

      # getSymbols gives an xts object with names like AAPL.Close.
      # I turn it into a normal data frame with a Date column.
      df <- data.frame(Date = index(prices), coredata(prices))
      names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
      write.csv(df, csv_file, row.names = FALSE)
      message(sym, ": downloaded ", nrow(df), " trading days")
    }

    # Keep only the dates I asked for and drop days with no close price
    df <- df[df$Date >= as.Date(from) & df$Date < as.Date(to) & !is.na(df$Close), ]
    rownames(df) <- NULL
    stocks[[sym]] <- df
  }

  if (length(stocks) == 0) stop("No stock data could be loaded.")
  stocks
}


# ---------------------------------------------------------------------
# get_mode()
# R doesn't have a mode function for numbers. mode() in R tells you the
# storage type, like "numeric". Stock prices almost never repeat to the
# cent, so I round to the nearest dollar first and then take the value
# that shows up the most.
# ---------------------------------------------------------------------
get_mode <- function(x, digits = 0) {
  x <- round(x[!is.na(x)], digits)
  if (length(x) == 0) return(NA)
  counts <- table(x)
  as.numeric(names(counts)[which.max(counts)])
}


# ---------------------------------------------------------------------
# calculate_statistics()
# Takes one stock's data frame and works out the stats on the closing
# price. It gives back a list with two parts.
#   summary   one row with mean, median, mode, sd and a few more
#   data      the same data frame plus the moving averages and the
#             daily return, so I can chart them
# ---------------------------------------------------------------------
calculate_statistics <- function(df, symbol = "", ma_short = 20, ma_long = 50) {
  close <- df$Close
  n <- length(close)

  # SMA() fails if n is bigger than the number of days, so check first
  df$SMA_short <- if (n >= ma_short) SMA(close, n = ma_short) else NA
  df$SMA_long  <- if (n >= ma_long)  SMA(close, n = ma_long)  else NA

  # Daily return in percent. The first day has nothing to compare to.
  df$Daily_Return <- c(NA, diff(close) / head(close, -1) * 100)

  summary <- data.frame(
    Symbol     = symbol,
    Days       = n,
    From       = min(df$Date),
    To         = max(df$Date),
    Mean       = mean(close),
    Median     = median(close),
    Mode       = get_mode(close),
    SD         = sd(close),
    Min        = min(close),
    Max        = max(close),
    Last_Close = tail(close, 1),
    SMA_20     = tail(df$SMA_short, 1),
    SMA_50     = tail(df$SMA_long, 1),
    Return_SD  = sd(df$Daily_Return, na.rm = TRUE)
  )

  list(summary = summary, data = df)
}


# ---------------------------------------------------------------------
# Display helpers
# ---------------------------------------------------------------------

# Two decimals with commas, like 1,234.56
fmt <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# The first and last few rows of one stock
display_stock <- function(df, symbol, n = 5) {
  cat("\n====================", symbol, "====================\n")
  cat("Trading days:", nrow(df), " From", format(min(df$Date)),
      "to", format(max(df$Date)), "\n")
  cat("\nFirst", n, "days\n")
  print(head(df, n), row.names = FALSE)
  cat("\nLast", n, "days\n")
  print(tail(df, n), row.names = FALSE)
}

# A quote box like the top of a Yahoo Finance page
display_quote <- function(df, symbol) {
  last <- df[nrow(df), ]
  prev <- df[nrow(df) - 1, ]
  change <- last$Close - prev$Close
  year <- df[df$Date > max(df$Date) - 365, ]

  quote <- data.frame(
    Item = c("Last close", "Change", "Change %", "Previous close", "Open",
             "Day's range", "52 week range", "Volume", "Avg volume"),
    Value = c(fmt(last$Close),
              fmt(change),
              paste0(fmt(change / prev$Close * 100), "%"),
              fmt(prev$Close),
              fmt(last$Open),
              paste(fmt(last$Low), "-", fmt(last$High)),
              paste(fmt(min(year$Low)), "-", fmt(max(year$High))),
              format(last$Volume, big.mark = ","),
              format(round(mean(year$Volume)), big.mark = ","))
  )
  cat("\n", symbol, " quote summary on ", format(last$Date), "\n", sep = "")
  print(quote, row.names = FALSE, right = FALSE)
}

# The statistics table for every stock, rounded so it fits on screen
display_statistics <- function(stats_table) {
  out <- stats_table
  num <- sapply(out, is.numeric)
  out[num] <- lapply(out[num], round, 2)
  cat("\n==================== PORTFOLIO STATISTICS (closing price) ====================\n")
  print(out, row.names = FALSE)
}


# ---------------------------------------------------------------------
# Charts
# ---------------------------------------------------------------------

# Line chart of the close with the 20 and 50 day moving averages
plot_price_ma <- function(df, symbol) {
  plot(df$Date, df$Close, type = "l", lwd = 2,
       main = paste(symbol, "closing price with moving averages"),
       xlab = "Date", ylab = "Price")
  lines(df$Date, df$SMA_short, col = "blue", lwd = 2)
  lines(df$Date, df$SMA_long, col = "red", lwd = 2)
  abline(h = mean(df$Close), col = "grey50", lty = 2)
  legend("topleft", bty = "n", lwd = c(2, 2, 2, 1), lty = c(1, 1, 1, 2),
         col = c("black", "blue", "red", "grey50"),
         legend = c("Close", "20 day SMA", "50 day SMA", "Mean"))
}

# Candlestick chart with volume, the way trading sites show it
plot_candles <- function(df, symbol) {
  x <- xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = df$Date)
  chartSeries(x, name = symbol, theme = chartTheme("white"),
              TA = "addVo();addSMA(n = 20, col = 'blue');addSMA(n = 50, col = 'red')")
}

# Saves the moving average charts as PNG files for my report
save_charts <- function(results, out_dir = "output") {
  if (!dir.exists(out_dir)) dir.create(out_dir)
  for (s in names(results)) {
    png(file.path(out_dir, paste0(s, "_price_ma.png")), width = 900, height = 550)
    plot_price_ma(results[[s]]$data, s)
    dev.off()
  }
  message("Charts saved in ", out_dir)
}
