# =====================================================================
# BDA400 Assignment 2. Technical Analysis using R, Preliminary Stage
# Antonio Yankov
# run_analysis.R
#
# This is the main script. It loads my functions, reads portfolio.txt,
# downloads the stock data, works out the statistics and shows
# everything as tables and charts.
#
# Before running it, set the working directory to this folder. In
# RStudio go to Session > Set Working Directory > To Source File Location.
# =====================================================================

source("stock_functions.R")

# ---------------------------------------------------------------------
# 1. Load the data for every stock in portfolio.txt
# ---------------------------------------------------------------------
start_date <- "2025-12-01"
end_date   <- "2026-12-01"

read_portfolio("portfolio.txt")

stocks <- load_stock_data("portfolio.txt", from = start_date, to = end_date)

# Each stock also goes in the Environment pane as its own data frame,
# so AAPL, MSFT and the others can be clicked on and viewed
list2env(stocks, envir = .GlobalEnv)
str(stocks, max.level = 1)

# ---------------------------------------------------------------------
# 2. Work out the statistics for each stock
# ---------------------------------------------------------------------
results <- lapply(names(stocks), function(s) calculate_statistics(stocks[[s]], s))
names(results) <- names(stocks)

# One table with a row per stock
portfolio_stats <- do.call(rbind, lapply(results, function(r) r$summary))
rownames(portfolio_stats) <- NULL

# ---------------------------------------------------------------------
# 3. Show the data and the statistics
# ---------------------------------------------------------------------
for (s in names(stocks)) {
  display_stock(stocks[[s]], s)
  display_quote(stocks[[s]], s)
}

display_statistics(portfolio_stats)

# The moving averages for one stock, last 10 days
tail(results$AAPL$data[, c("Date", "Close", "SMA_short", "SMA_long", "Daily_Return")], 10)

# RStudio's table viewer. Only works in RStudio, so I check first.
if (interactive()) {
  View(stocks$AAPL, "AAPL data")
  View(portfolio_stats, "Portfolio statistics")
}

# ---------------------------------------------------------------------
# 4. Charts
# ---------------------------------------------------------------------
for (s in names(results)) plot_price_ma(results[[s]]$data, s)

plot_candles(stocks$AAPL, "AAPL")

# ---------------------------------------------------------------------
# 5. Save the results for my report
# ---------------------------------------------------------------------
save_charts(results, "output")
write.csv(portfolio_stats, "output/portfolio_statistics.csv", row.names = FALSE)
