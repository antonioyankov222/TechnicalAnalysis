# =====================================================================
# BDA400 Assignment 6. Technical Analysis using R, Visualization Phase
# Antonio Yankov
#
# app.R  My portfolio dashboard in R Shiny
#
# What it does
#   Gets stock prices from Yahoo Finance with quantmod
#   Lets you pick the stock, the dates and Daily, Weekly or Monthly bars
#   Draws a candlestick, line, area or OHLC bar chart with ggplot2
#   Turns Moving Averages, RSI and MACD on and off
#   Uses a trading rule to mark Buy and Sell bars right on the chart
#
# The indicators are my own functions from Assignment 5, so the
# Assignment5 folder has to be next to this one, like it is in my repo.
#
# How to run. Open this file in RStudio and click Run App.
# Or in the console run shiny::runApp("Assignment6") from the
# TechnicalAnalysis folder.
#
# The code is split into the same steps as the instructions.
#   Step 1  Data collection and setup
#   Step 2  Visualizing stock data (time frames, chart types, the UI)
#   Step 3  Overlay technical indicators
#   Step 4  Trading rules and annotations
#   Then the server, which puts all the steps together
# =====================================================================


# =====================================================================
# STEP 1. DATA COLLECTION AND SETUP
# =====================================================================

# Install the packages only if they're missing, then load them
needed <- c("shiny", "ggplot2", "quantmod")
missing_pkgs <- needed[!sapply(needed, requireNamespace, quietly = TRUE)]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)

library(shiny)
library(ggplot2)
library(quantmod)

# My indicator functions from Assignment 5. ema.R has to come before
# macd.R because macd() uses ema().
a5_files <- file.path("..", "Assignment5",
                      c("sma.R", "ema.R", "macd.R", "rsi.R", "crossover.R", "crossunder.R"))
if (!all(file.exists(a5_files))) {
  stop("Can't find my Assignment 5 indicator files. Keep the Assignment5 folder next to Assignment6.")
}
for (f in a5_files) source(f)

# The stocks from my portfolio file in Assignment 2. If the file isn't
# there I just use the same five symbols.
portfolio_file <- file.path("..", "Assignment2", "portfolio.txt")
portfolio_symbols <- if (file.exists(portfolio_file)) {
  s <- trimws(readLines(portfolio_file, warn = FALSE))
  s[s != ""]
} else {
  c("AAPL", "MSFT", "NVDA", "SHOP.TO", "RY.TO")
}

# I download from 2018 so there's plenty of history. The indicators are
# worked out on all of it and then the chart only shows the dates you
# pick. That way a 50 day MA already has a value on the first day shown.
data_start <- as.Date("2018-01-01")

# Puts any price table into the same shape. Date, Open, High, Low,
# Close, Volume. This is my missing data handling.
clean_prices <- function(df) {
  names(df) <- tolower(names(df))
  if (!all(c("date", "close") %in% names(df))) {
    stop("The data needs at least a Date and a Close column.")
  }
  # Anything that isn't a number, like text in an uploaded file, turns
  # into NA here
  num <- function(col) if (col %in% names(df)) suppressWarnings(as.numeric(df[[col]])) else NA_real_
  out <- data.frame(Date   = tryCatch(as.Date(df$date), error = function(e) as.Date(NA)),
                    Open   = num("open"),
                    High   = num("high"),
                    Low    = num("low"),
                    Close  = num("close"),
                    Volume = num("volume"))

  # Days with no date or no real close price are dropped. A close of 0,
  # below 0 or Inf can't be right. Those are usually holidays where
  # Yahoo sends a row of NA.
  out <- out[!is.na(out$Date) & is.finite(out$Close) & out$Close > 0, ]

  # Same for the open, high and low. Bad ones become missing.
  for (col in c("Open", "High", "Low")) {
    bad <- !is.finite(out[[col]]) | out[[col]] <= 0
    out[[col]][bad] <- NA
  }
  # A high under the low is a broken row, so I drop it
  out <- out[is.na(out$High) | is.na(out$Low) | out$High >= out$Low, ]

  # A missing open becomes the close, and the high and low stretch to
  # cover the open and close. That's a made up flat candle, so it's
  # only there so the chart still draws. The indicators only use the
  # close, so they don't change.
  gap <- is.na(out$Open)
  out$Open[gap] <- out$Close[gap]
  out$High <- pmax(out$High, out$Open, out$Close, na.rm = TRUE)
  out$Low  <- pmin(out$Low,  out$Open, out$Close, na.rm = TRUE)

  # Volume can't be missing or below 0
  out$Volume[!is.finite(out$Volume) | out$Volume < 0] <- 0

  # Sort by date and drop any repeated days
  out <- out[order(out$Date), ]
  out <- out[!duplicated(out$Date), ]
  rownames(out) <- NULL
  out
}

# Gets the prices for one symbol. It tries the main source first and the
# backup second, so the app still works if Yahoo is down or there's no
# internet. Results are kept in a cache so switching back to a stock
# doesn't download it again. The date is part of the cache name, so the
# next day it downloads fresh prices.
price_cache <- new.env()

fetch_prices <- function(stock_symbol, prefer_saved = FALSE) {
  key <- paste(stock_symbol, prefer_saved, Sys.Date())
  if (exists(key, envir = price_cache, inherits = FALSE)) {
    return(get(key, envir = price_cache, inherits = FALSE))
  }

  # Source 1. Yahoo Finance through quantmod, like Step 1 in the instructions
  # The whole thing is inside tryCatch(), so if the download works but
  # the cleaning breaks, it still moves on to the saved copy.
  from_yahoo <- function() {
    tryCatch({
      stock_data <- suppressWarnings(getSymbols(stock_symbol, src = "yahoo",
                                                from = data_start, to = Sys.Date() + 1,
                                                auto.assign = FALSE))
      if (is.null(stock_data) || nrow(stock_data) == 0) return(NULL)
      df <- data.frame(Date = index(stock_data), coredata(stock_data))
      names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")[seq_len(ncol(df))]
      clean_prices(df)
    }, error = function(e) NULL)
  }

  # Source 2. The CSV copy that my Assignment 2 script saved
  saved_file <- file.path("..", "Assignment2", "data", paste0(stock_symbol, ".csv"))
  from_saved <- function() {
    if (!file.exists(saved_file)) return(NULL)
    tryCatch(clean_prices(read.csv(saved_file)), error = function(e) NULL)
  }

  if (prefer_saved) {
    sources <- list(saved = from_saved, yahoo = from_yahoo)
  } else {
    sources <- list(yahoo = from_yahoo, saved = from_saved)
  }

  for (i in seq_along(sources)) {
    df <- sources[[i]]()
    if (!is.null(df) && nrow(df) > 0) {
      label <- if (names(sources)[i] == "yahoo") "Yahoo Finance" else "the saved copy from Assignment 2"
      if (i == 2) label <- paste(label, "(the first source didn't work)")
      result <- list(data = df, source = label, symbol = stock_symbol)
      assign(key, result, envir = price_cache)
      return(result)
    }
  }

  list(data = NULL, symbol = stock_symbol,
       message = paste0("Couldn't get any data for ", stock_symbol,
                        ". Check the symbol or your internet connection."))
}


# =====================================================================
# STEP 2. VISUALIZING STOCK DATA
# =====================================================================

# Daily, Weekly or Monthly. For weekly and monthly bars I group the days
# and take the first open, the highest high, the lowest low, the last
# close and the total volume. quantmod's to.weekly() does the same
# thing but I wanted to see how it works.
# Each bar is dated by the Monday of its week or the 1st of its month,
# like most charting sites do. I first used the last trading day, but
# then this month's bar (only a few days so far) sat right on top of
# last month's bar. Last_Day keeps the real last trading day for the
# "Last close" box.
# The server cuts off the days after your end date before this runs, so
# a bar never has prices from after the end date. And a week or month
# that starts before your start date is left out of the chart, so every
# bar you see only has days inside your dates.
change_time_frame <- function(df, time_frame) {
  # No days at all (the end date is before the data starts). Then there's
  # nothing to group, and the server shows a message instead of an error.
  if (time_frame == "Daily" || nrow(df) == 0) {
    df$Last_Day <- df$Date
    return(df)
  }

  if (time_frame == "Weekly") {
    # Days since a Monday divided by 7, so every Monday starts a new group.
    # Day 4 in R's date numbers is Monday 5 Jan 1970.
    group <- (as.integer(df$Date) - 4) %/% 7
    start <- function(g) as.Date(((as.integer(g$Date[1]) - 4) %/% 7) * 7 + 4, origin = "1970-01-01")
  } else {
    group <- format(df$Date, "%Y-%m")
    start <- function(g) as.Date(paste0(format(g$Date[1], "%Y-%m"), "-01"))
  }

  bars <- lapply(split(df, factor(group, levels = unique(group))), function(g) {
    data.frame(Date   = start(g),
               Last_Day = max(g$Date),
               Open   = g$Open[1],
               High   = max(g$High),
               Low    = min(g$Low),
               Close  = g$Close[nrow(g)],
               Volume = sum(g$Volume))
  })
  out <- do.call(rbind, bars)
  rownames(out) <- NULL
  out
}

# Width of one candle in days. About 70 percent of the usual gap
# between bars, so daily, weekly and monthly candles all look right.
bar_width <- function(dates) {
  if (length(dates) < 2) return(0.7)
  0.7 * as.numeric(median(diff(dates)))
}

# The main price chart. Each chart type is its own set of ggplot layers.
price_layers <- function(d, chart_type) {
  up   <- d[d$Close >= d$Open, ]
  down <- d[d$Close <  d$Open, ]

  if (chart_type == "Candlestick") {
    list(
      # the wick from low to high
      geom_segment(data = up,   aes(x = Date, xend = Date, y = Low, yend = High), colour = "#1b9e77"),
      geom_segment(data = down, aes(x = Date, xend = Date, y = Low, yend = High), colour = "#d95f02"),
      # the body from open to close
      geom_rect(data = up,   aes(xmin = x0, xmax = x1, ymin = Open, ymax = Close),
                fill = "#1b9e77", colour = "#1b9e77", inherit.aes = FALSE),
      geom_rect(data = down, aes(xmin = x0, xmax = x1, ymin = Close, ymax = Open),
                fill = "#d95f02", colour = "#d95f02", inherit.aes = FALSE)
    )
  } else if (chart_type == "OHLC bars") {
    list(
      geom_segment(data = d, aes(x = Date, xend = Date, y = Low, yend = High), colour = "grey25"),
      geom_segment(data = d, aes(x = x0, xend = Date, y = Open, yend = Open), colour = "grey25"),   # open on the left
      geom_segment(data = d, aes(x = Date, xend = x1, y = Close, yend = Close), colour = "grey25")  # close on the right
    )
  } else if (chart_type == "Area") {
    list(
      geom_ribbon(data = d, aes(x = Date, ymin = Base, ymax = Close), fill = "steelblue", alpha = 0.25),
      geom_line(data = d, aes(x = Date, y = Close), colour = "steelblue4", linewidth = 0.7)
    )
  } else {
    list(geom_line(data = d, aes(x = Date, y = Close), colour = "grey15", linewidth = 0.7))
  }
}

# Draws the price chart with the RSI and MACD panels under it. The
# panels are lined up so the dates match. The price chart gets more
# room than the indicator panels.
draw_stack <- function(plots, heights) {
  if (length(plots) == 1) {
    print(plots[[1]])
    return(invisible(NULL))
  }
  grobs <- lapply(plots, ggplotGrob)
  # Make the left edges line up even when the y labels are different widths
  if (length(unique(sapply(grobs, function(g) length(g$widths)))) == 1) {
    widths <- do.call(grid::unit.pmax, lapply(grobs, function(g) g$widths))
    for (i in seq_along(grobs)) grobs[[i]]$widths <- widths
  }
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(
    length(grobs), 1, heights = grid::unit(heights, "null"))))
  for (i in seq_along(grobs)) {
    grid::pushViewport(grid::viewport(layout.pos.row = i, layout.pos.col = 1))
    grid::grid.draw(grobs[[i]])
    grid::popViewport()
  }
  invisible(NULL)
}

# A little box for the numbers above the chart
stat_box <- function(title, value, note) {
  div(class = "stat", div(class = "lbl", title), div(class = "num", value), div(class = "note", note))
}
pct <- function(x) sprintf("%+.1f%%", 100 * x)

# ---------------------------------------------------------------------
# The UI. Everything you can click is in the sidebar.
# ---------------------------------------------------------------------
rule_choices <- c("Moving average crossover" = "ma",
                  "MA crossover with RSI filter" = "ma_rsi",
                  "MACD crossover" = "macd",
                  "RSI leaving oversold or overbought" = "rsi")

ui <- fluidPage(
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly"),
  tags$head(tags$style(HTML("
    .stat {background:#f4f6f8; border-radius:8px; padding:10px 14px; margin-bottom:12px; min-height:92px;}
    .stat .lbl {font-size:0.8em; color:#5c6b7a; text-transform:uppercase; letter-spacing:0.03em;}
    .stat .num {font-size:1.35em; font-weight:600;}
    .stat .note {font-size:0.85em; color:#5c6b7a;}
    .sidebar h5 {margin-top:14px;}
  "))),

  titlePanel("Antonio's Portfolio Dashboard"),

  sidebarLayout(
    sidebarPanel(
      width = 3, class = "sidebar",

      h5("Stock"),
      selectInput("symbol", "Pick a stock from my portfolio:", choices = portfolio_symbols),
      textInput("custom_symbol", "Or type any Yahoo symbol:", placeholder = "like TSLA or SHOP.TO"),
      radioButtons("data_source", "Data source:",
                   choices = c("Yahoo Finance" = "yahoo",
                               "Saved copy from Assignment 2" = "saved",
                               "Upload my own CSV" = "upload")),
      conditionalPanel("input.data_source == 'upload'",
                       fileInput("upload", "CSV with Date, Open, High, Low, Close, Volume", accept = ".csv")),

      h5("Chart"),
      dateRangeInput("date_range", "Select Date Range:",
                     start = Sys.Date() - 365, end = Sys.Date(),
                     min = data_start, max = Sys.Date()),
      selectInput("time_frame", "Select Time Frame:", choices = c("Daily", "Weekly", "Monthly")),
      selectInput("chart_type", "Chart type:", choices = c("Candlestick", "Line", "Area", "OHLC bars")),

      h5("Indicators"),
      checkboxGroupInput("technical_indicators", "Show on the chart:",
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = "Moving Averages"),
      fluidRow(
        column(4, selectInput("ma_type", "MA type", c("SMA", "EMA"))),
        column(4, numericInput("ma_short", "Short", 20, min = 2, max = 200)),
        column(4, numericInput("ma_long", "Long", 50, min = 3, max = 400))
      ),
      fluidRow(
        column(4, numericInput("rsi_period", "RSI", 14, min = 2, max = 100)),
        column(8, sliderInput("rsi_levels", "Oversold and overbought", min = 5, max = 95, value = c(30, 70)))
      ),
      tags$label(class = "control-label", "MACD periods"),
      fluidRow(
        column(4, numericInput("macd_fast", "Fast", 12, min = 2, max = 100)),
        column(4, numericInput("macd_slow", "Slow", 26, min = 3, max = 200)),
        column(4, numericInput("macd_signal", "Signal", 9, min = 2, max = 100))
      ),

      h5("Trading rule"),
      selectInput("rule", "Signals come from:", choices = rule_choices),
      checkboxInput("show_signals", "Label the Buy and Sell bars", TRUE),
      checkboxInput("shade_trend", "Shade where the short MA is above or below the long MA", TRUE)
    ),

    mainPanel(
      width = 9,
      uiOutput("status"),
      uiOutput("cards"),
      tabsetPanel(
        tabPanel("Chart", br(), plotOutput("stock_chart", height = "auto")),
        tabPanel("Signals", br(), tableOutput("signal_table")),
        tabPanel("Data", br(),
                 downloadButton("download", "Download this data as CSV"), br(), br(),
                 tableOutput("data_preview")),
        tabPanel("How it works", br(), uiOutput("about"))
      )
    )
  )
)


# =====================================================================
# STEP 3. OVERLAY TECHNICAL INDICATORS
# =====================================================================

# sma() from Assignment 5 gives one value per full window, so it's
# shorter than the data. pad() puts NA at the front to line it up.
pad <- function(values, n) c(rep(NA, n - length(values)), values)

add_indicators <- function(df, ma_type, ma_short, ma_long, rsi_period,
                           macd_fast, macd_slow, macd_signal) {
  n <- nrow(df)
  close <- df$Close

  # If there are fewer bars than the period, the MA is just left empty.
  # The server only stops you when the MA is actually needed.
  moving_average <- if (ma_type == "EMA") {
    function(x, p) ema(x, p)
  } else {
    function(x, p) if (length(x) < p) rep(NA_real_, length(x)) else pad(sma(x, p), length(x))
  }
  df$MA_Short <- moving_average(close, ma_short)
  df$MA_Long  <- moving_average(close, ma_long)

  df$RSI <- suppressWarnings(rsi(close, rsi_period))

  # My macd() stops if fast isn't smaller than slow. The server only
  # allows that when MACD isn't being used, so then it's just left empty.
  if (macd_fast < macd_slow) {
    m <- macd(close, macd_fast, macd_slow, macd_signal)
    df$MACD        <- m$macd_line
    df$MACD_Signal <- m$signal_line
    df$MACD_Hist   <- m$histogram
  } else {
    df$MACD <- df$MACD_Signal <- df$MACD_Hist <- NA_real_
  }
  df
}

# The RSI panel that goes under the price chart
rsi_panel <- function(d, rsi_period, levels, xr, signal_lines) {
  ggplot(d, aes(x = Date, y = RSI)) +
    annotate("rect", xmin = xr[1], xmax = xr[2], ymin = levels[1], ymax = levels[2],
             fill = "purple", alpha = 0.06) +
    geom_hline(yintercept = levels, linetype = "dashed", colour = "grey45") +
    signal_lines +
    geom_line(colour = "purple", linewidth = 0.7, na.rm = TRUE) +
    scale_y_continuous(limits = c(0, 100), breaks = c(0, levels, 100)) +
    coord_cartesian(xlim = xr) +
    labs(title = paste0("RSI (", rsi_period, ")"), x = NULL, y = NULL) +
    theme_minimal(base_size = 12)
}

# The MACD panel. Bars are the histogram, the blue line is MACD and the
# orange line is the signal line.
macd_panel <- function(d, fast, slow, sig, xr, w, signal_lines) {
  ggplot(d, aes(x = Date)) +
    geom_hline(yintercept = 0, colour = "grey60") +
    signal_lines +
    geom_col(aes(y = MACD_Hist, fill = MACD_Hist >= 0), width = w, alpha = 0.6) +
    geom_line(aes(y = MACD, colour = "MACD"), linewidth = 0.7) +
    geom_line(aes(y = MACD_Signal, colour = "Signal"), linewidth = 0.7) +
    scale_fill_manual(values = c(`TRUE` = "#1b9e77", `FALSE` = "#d95f02"), guide = "none") +
    scale_colour_manual(values = c(MACD = "#1f78b4", Signal = "#ff7f00"), name = NULL) +
    coord_cartesian(xlim = xr) +
    labs(title = paste0("MACD (", fast, ", ", slow, ", ", sig, ")"), x = NULL, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top", legend.justification = "left")
}


# =====================================================================
# STEP 4. TRADING RULES AND ANNOTATIONS
# =====================================================================

# Every rule gives Buy on the bar where the signal starts, Sell on the
# bar where it ends and Hold on all the other bars.
#
#   ma      Buy when the short MA crosses above the long MA.
#           Sell when it crosses below. This is the rule from the
#           instructions.
#   ma_rsi  Same as ma, but no Buy if RSI is already overbought and
#           no Sell if RSI is already oversold. So I don't buy at
#           the top or sell at the bottom.
#   macd    Buy when MACD crosses above its signal line. Sell when it
#           crosses below.
#   rsi     Buy when RSI comes back up over the oversold line. Sell
#           when it drops back under the overbought line.
#
# The example in the instructions labels every bar Buy or Sell
# depending on which MA is on top. That puts a label on every bar and
# you can't read the chart. So I only label the bar where the cross
# happens, and the shading shows which MA is on top the rest of the time.
add_signals <- function(df, rule, oversold, overbought) {
  n <- nrow(df)
  rsi_ok <- !is.na(df$RSI)

  # crossover() and crossunder() are my functions from Assignment 5
  ma_cross   <- crossover(df$MA_Short, df$MA_Long)                # Up, Down or None
  macd_cross <- crossover(df$MACD, df$MACD_Signal)                # Up, Down or None
  rsi_up     <- crossover(df$RSI, rep(oversold, n))               # Up = left oversold
  rsi_down   <- crossunder(df$RSI, rep(overbought, n))            # True = left overbought

  buy <- switch(rule,
    ma     = ma_cross == "Up",
    ma_rsi = ma_cross == "Up" & rsi_ok & df$RSI < overbought,
    macd   = macd_cross == "Up",
    rsi    = rsi_up == "Up")
  sell <- switch(rule,
    ma     = ma_cross == "Down",
    ma_rsi = ma_cross == "Down" & rsi_ok & df$RSI > oversold,
    macd   = macd_cross == "Down",
    rsi    = rsi_down == "True")

  # A missing value is never a signal, so NA counts as no
  buy[is.na(buy)]   <- FALSE
  sell[is.na(sell)] <- FALSE
  df$Signal <- ifelse(buy, "Buy", ifelse(sell, "Sell", "Hold"))

  # Which MA is on top on each bar. Used for the shading. If they're
  # exactly equal neither one is on top, so that's Neutral.
  df$Trend <- ifelse(is.na(df$MA_Short) | is.na(df$MA_Long), NA,
              ifelse(df$MA_Short > df$MA_Long, "Bullish",
              ifelse(df$MA_Short < df$MA_Long, "Bearish", "Neutral")))

  # How the price did 10 bars after each bar. Handy for checking signals.
  # The days after your end date are already cut off, so a signal near
  # the end just shows NA here instead of peeking past your dates.
  k <- min(10, n)
  later <- c(df$Close[-seq_len(k)], rep(NA, k))
  df$Change_10_Bars <- round((later / df$Close - 1) * 100, 2)
  df
}

# A quick test of the rule on the dates shown. Buy at the close of a Buy
# bar, sell at the close of a Sell bar, and compare with just holding the
# stock the whole time. No trading fees.
# It's a bit too kind to my rule. You only know a bar's signal once that
# bar closes, so in real life you'd buy a little later than that close.
# It also uses the close and not the adjusted price, so dividends aren't
# in it. That matters most for a bank like RY.TO.
# A Buy while already holding doesn't buy twice, so the number of
# signals isn't the number of trades.
# It starts with no shares on the first bar shown, even if the last
# signal before the start date was a Buy.
backtest <- function(d) {
  holding <- 0
  position <- numeric(nrow(d))
  for (i in seq_len(nrow(d))) {
    if (d$Signal[i] == "Buy")  holding <- 1
    if (d$Signal[i] == "Sell") holding <- 0
    position[i] <- holding
  }
  bar_return <- c(0, diff(d$Close) / head(d$Close, -1))
  # Yesterday's position earns today's return
  strategy <- prod(1 + bar_return * c(0, head(position, -1))) - 1
  list(strategy = strategy,
       buy_hold = d$Close[nrow(d)] / d$Close[1] - 1,
       buys = sum(d$Signal == "Buy"),
       sells = sum(d$Signal == "Sell"))
}

# The Buy and Sell labels on the price chart. Green arrows under the bar
# for Buy and orange arrows over the bar for Sell.
signal_layers <- function(d) {
  gap <- diff(range(c(d$Low, d$High))) * 0.04
  buys  <- d[d$Signal == "Buy", ]
  sells <- d[d$Signal == "Sell", ]
  buys$y  <- buys$Low - gap
  sells$y <- sells$High + gap
  list(
    geom_point(data = buys,  aes(x = Date, y = y), shape = 24, size = 3, fill = "#1b9e77", colour = "#0b5d46"),
    geom_point(data = sells, aes(x = Date, y = y), shape = 25, size = 3, fill = "#d95f02", colour = "#8a3d01"),
    geom_label(data = buys,  aes(x = Date, y = y, label = Signal), vjust = 1.5, size = 3.2,
               colour = "#0b5d46"),
    geom_label(data = sells, aes(x = Date, y = y, label = Signal), vjust = -0.6, size = 3.2,
               colour = "#8a3d01")
  )
}

# Thin dashed lines at each signal in the RSI and MACD panels, so you
# can see what those indicators were doing at the same time
signal_vlines <- function(d) {
  layers <- list()
  if (any(d$Signal == "Buy")) {
    layers <- c(layers, list(geom_vline(xintercept = d$Date[d$Signal == "Buy"],
                                        colour = "#1b9e77", linetype = "dotted")))
  }
  if (any(d$Signal == "Sell")) {
    layers <- c(layers, list(geom_vline(xintercept = d$Date[d$Signal == "Sell"],
                                        colour = "#d95f02", linetype = "dotted")))
  }
  layers
}


# =====================================================================
# THE SERVER. This is where the steps come together.
# =====================================================================
server <- function(input, output, session) {

  # ----- Step 1. Which stock and where the data comes from ----------

  # A typed symbol wins over the dropdown. debounce() waits until I stop
  # typing for a second so it doesn't download on every letter.
  typed_symbol <- debounce(reactive(toupper(trimws(input$custom_symbol))), 1000)
  chosen_symbol <- reactive({
    s <- typed_symbol()
    if (nzchar(s)) s else input$symbol
  })

  prices <- reactive({
    if (input$data_source == "upload") {
      validate(need(!is.null(input$upload), "Upload a CSV file to use this option."))
      df <- tryCatch(clean_prices(read.csv(input$upload$datapath)),
                     error = function(e) NULL)
      validate(need(!is.null(df) && nrow(df) > 0,
                    "Couldn't read that file. It needs Date and Close columns at least."))
      return(list(data = df, source = paste("your file", input$upload$name),
                  symbol = sub("\\.csv$", "", input$upload$name)))
    }
    result <- withProgress(message = paste("Getting", chosen_symbol(), "prices"), {
      fetch_prices(chosen_symbol(), prefer_saved = input$data_source == "saved")
    })
    validate(need(!is.null(result$data), result$message))
    result
  })

  # ----- Steps 2 to 4 on the whole history --------------------------
  analysed <- reactive({
    # Every period has to be a whole number inside the range of its box.
    # The boxes already stop most bad values but you can still type them.
    whole <- function(x, lo, hi) {
      is.numeric(x) && length(x) == 1 && is.finite(x) && x == round(x) && x >= lo && x <= hi
    }
    validate(need(whole(input$ma_short, 2, 200) && whole(input$ma_long, 3, 400) &&
                  whole(input$rsi_period, 2, 100) && whole(input$macd_fast, 2, 100) &&
                  whole(input$macd_slow, 3, 200) && whole(input$macd_signal, 2, 100),
                  "Each period has to be a whole number inside the range of its box."))
    # Which indicators are actually used. One counts if it's ticked or if
    # the trading rule or the shading needs it. Settings for the ones you
    # aren't using can't block the dashboard.
    shown <- input$technical_indicators
    uses_ma   <- "Moving Averages" %in% shown || input$rule %in% c("ma", "ma_rsi") ||
      isTRUE(input$shade_trend)
    uses_rsi  <- "RSI" %in% shown || input$rule %in% c("ma_rsi", "rsi")
    uses_macd <- "MACD" %in% shown || input$rule == "macd"
    validate(need(!uses_ma || input$ma_short < input$ma_long,
                  "The short MA has to be shorter than the long MA."))
    validate(need(!uses_macd || input$macd_fast < input$macd_slow,
                  "MACD fast has to be smaller than MACD slow."))
    validate(need(!uses_rsi || input$rsi_levels[1] < input$rsi_levels[2],
                  "The oversold and overbought levels can't be the same."))
    validate(need(length(input$date_range) == 2 && !any(is.na(input$date_range)),
                  "Pick a start and an end date."))
    validate(need(input$date_range[1] < input$date_range[2],
                  "The start date has to be before the end date."))

    # Step 2. Cut off the days after the end date first, then make the
    # Daily, Weekly or Monthly bars. The days before the start date stay
    # in for now so the indicators can warm up.
    daily <- prices()$data
    daily <- daily[daily$Date <= input$date_range[2], ]
    df <- change_time_frame(daily, input$time_frame)

    # Only check the periods that are actually used
    longest <- c(
      if (uses_ma) input$ma_long,
      if (uses_rsi) input$rsi_period,
      if (uses_macd) input$macd_slow + input$macd_signal)
    longest <- max(c(longest, 2))
    validate(need(nrow(df) > longest + 1,
                  paste0("Only ", nrow(df), " ", tolower(input$time_frame),
                         " bars of data. That's not enough for a ", longest,
                         " bar setting. Try shorter periods or a smaller time frame.")))

    # Step 3. Indicators
    df <- add_indicators(df, input$ma_type, input$ma_short, input$ma_long, input$rsi_period,
                         input$macd_fast, input$macd_slow, input$macd_signal)

    # Step 4. Trading rule
    add_signals(df, input$rule, input$rsi_levels[1], input$rsi_levels[2])
  })

  # ----- Step 2. Filter by the date range ----------------------------
  # The end date was already used above. Here the bars that start before
  # the start date come off. A Weekly or Monthly bar is dated by the
  # first day of its week or month, so no bar has days from before the
  # start date.
  filtered_data <- reactive({
    df <- analysed()
    d <- subset(df, Date >= input$date_range[1] & Date <= input$date_range[2])
    validate(need(nrow(d) >= 2, "There's no data in that date range. Try a wider range."))
    d
  })

  # ----- Text and number boxes above the chart ----------------------
  output$status <- renderUI({
    p <- prices()
    tags$p(class = "text-muted",
           paste0(p$symbol, " from ", p$source, ". ",
                  "Indicators are my own Assignment 5 functions."))
  })

  output$cards <- renderUI({
    d <- filtered_data()
    bt <- backtest(d)
    last_row <- d[nrow(d), ]
    sig <- d[d$Signal != "Hold", ]
    # Last_Day, because a weekly or monthly signal only shows up once the
    # bar's last day closes. For daily bars it's the same date.
    last_sig <- if (nrow(sig) > 0) {
      paste(sig$Signal[nrow(sig)], format(sig$Last_Day[nrow(sig)], "%b %d, %Y"))
    } else "None in this range"
    # Too few bars for the 50-day average means no trend yet
    trend_now <- if (is.na(last_row$Trend)) "MAs need more bars" else
      paste("MAs look", tolower(last_row$Trend))

    fluidRow(
      column(3, stat_box("Last close", sprintf("%.2f", last_row$Close),
                         format(last_row$Last_Day, "%b %d, %Y"))),
      column(3, stat_box("Change in range", pct(bt$buy_hold),
                         paste(nrow(d), tolower(input$time_frame), "bars"))),
      column(3, stat_box("My rule vs buy and hold",
                         paste(pct(bt$strategy), "vs", pct(bt$buy_hold)),
                         paste(bt$buys, "buy and", bt$sells, "sell signals"))),
      column(3, stat_box("Last signal", last_sig, trend_now))
    )
  })

  # ----- The chart. Steps 2, 3 and 4 drawn together -----------------
  output$stock_chart <- renderPlot({
    d <- filtered_data()
    sym <- prices()$symbol
    w <- bar_width(d$Date)
    d$x0 <- d$Date - w / 2
    d$x1 <- d$Date + w / 2
    d$Base <- min(d$Low) * 0.98
    xr <- range(c(d$x0, d$x1))

    # Step 2. The base chart
    p <- ggplot(d, aes(x = Date))

    # Step 4. Light green where the short MA is on top, light red where
    # it's under. Drawn first so it sits behind the price.
    if (isTRUE(input$shade_trend)) {
      bull <- d[!is.na(d$Trend) & d$Trend == "Bullish", ]
      bear <- d[!is.na(d$Trend) & d$Trend == "Bearish", ]
      p <- p +
        geom_rect(data = bull, aes(xmin = x0, xmax = x1, ymin = -Inf, ymax = Inf),
                  fill = "#1b9e77", alpha = 0.07, inherit.aes = FALSE) +
        geom_rect(data = bear, aes(xmin = x0, xmax = x1, ymin = -Inf, ymax = Inf),
                  fill = "#d95f02", alpha = 0.07, inherit.aes = FALSE)
    }

    p <- p + price_layers(d, input$chart_type)

    # Step 3. Moving averages as extra layers on the price chart
    if ("Moving Averages" %in% input$technical_indicators) {
      short_lab <- paste(input$ma_type, input$ma_short)
      long_lab  <- paste(input$ma_type, input$ma_long)
      ma_df <- rbind(data.frame(Date = d$Date, Value = d$MA_Short, Line = short_lab),
                     data.frame(Date = d$Date, Value = d$MA_Long,  Line = long_lab))
      ma_df$Line <- factor(ma_df$Line, levels = c(short_lab, long_lab))
      p <- p +
        geom_line(data = ma_df, aes(x = Date, y = Value, colour = Line),
                  linewidth = 0.8, na.rm = TRUE) +
        scale_colour_manual(values = setNames(c("#1f78b4", "#e6ab02"), c(short_lab, long_lab)),
                            name = NULL)
    }

    # Step 4. Buy and Sell labels on the bars
    if (isTRUE(input$show_signals) && any(d$Signal != "Hold")) {
      p <- p + signal_layers(d)
    }

    rule_name <- names(rule_choices)[rule_choices == input$rule]
    p <- p +
      coord_cartesian(xlim = xr) +
      labs(title = paste(sym, input$time_frame,
                         switch(input$chart_type, "OHLC bars" = "OHLC bar", tolower(input$chart_type)),
                         "chart"),
           # "moving average crossover" but keep MA, MACD and RSI in capitals
           subtitle = paste("Signals from",
                            sub("^Moving", "moving", rule_name)),
           x = NULL, y = "Price") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "top", legend.justification = "left",
            plot.title = element_text(face = "bold"))

    # Step 3. RSI and MACD go in their own panels under the price because
    # they're on a different scale (RSI is 0 to 100, MACD is around 0)
    plots <- list(p)
    heights <- 3
    vlines <- if (isTRUE(input$show_signals)) signal_vlines(d) else list()
    if ("RSI" %in% input$technical_indicators) {
      plots <- c(plots, list(rsi_panel(d, input$rsi_period, input$rsi_levels, xr, vlines)))
      heights <- c(heights, 1.2)
    }
    if ("MACD" %in% input$technical_indicators) {
      plots <- c(plots, list(macd_panel(d, input$macd_fast, input$macd_slow, input$macd_signal,
                                        xr, w, vlines)))
      heights <- c(heights, 1.4)
    }
    draw_stack(plots, heights)
  }, height = function() {
    480 + 190 * sum(c("RSI", "MACD") %in% input$technical_indicators)
  })

  # ----- The Signals tab --------------------------------------------
  output$signal_table <- renderTable({
    d <- filtered_data()
    s <- d[d$Signal != "Hold", ]
    validate(need(nrow(s) > 0, "No Buy or Sell signals in this date range with this rule."))
    # The date is the bar's last trading day, when the signal really happens
    data.frame(Date = format(s$Last_Day, "%Y-%m-%d"),
               Signal = s$Signal,
               Close = s$Close,
               `Short MA` = s$MA_Short,
               `Long MA` = s$MA_Long,
               RSI = s$RSI,
               MACD = s$MACD,
               `Change 10 bars later (%)` = s$Change_10_Bars,
               check.names = FALSE)
  }, digits = 2, striped = TRUE)

  # ----- The Data tab -----------------------------------------------
  output$data_preview <- renderTable({
    d <- tail(filtered_data(), 20)
    d$Date <- format(d$Date, "%Y-%m-%d")
    d$Volume <- format(round(d$Volume), big.mark = ",")
    d[, c("Date", "Open", "High", "Low", "Close", "Volume", "MA_Short", "MA_Long",
          "RSI", "MACD", "MACD_Signal", "Signal")]
  }, digits = 2, striped = TRUE)

  output$download <- downloadHandler(
    filename = function() paste0(prices()$symbol, "_", tolower(input$time_frame), "_signals.csv"),
    content = function(file) write.csv(filtered_data(), file, row.names = FALSE)
  )

  # ----- The How it works tab ---------------------------------------
  output$about <- renderUI({
    tagList(
      h4("How to use it"),
      p("Pick a stock on the left or type any symbol Yahoo knows. Then pick the dates and Daily, Weekly or Monthly bars. The chart and the numbers update right away."),
      p("The prices come from Yahoo Finance. If Yahoo doesn't answer, the app uses the copy my Assignment 2 script saved. You can also upload your own CSV."),
      h4("Indicators"),
      p("Tick Moving Averages, RSI or MACD to turn each one on or off. You can change the periods too. Moving averages sit on top of the price. RSI and MACD get their own panel under it because their scale is different."),
      h4("Trading rules"),
      tags$ul(
        tags$li("Moving average crossover. Buy when the short MA crosses above the long MA and sell when it crosses below."),
        tags$li("MA crossover with RSI filter. Same thing but it skips a buy when RSI is already overbought and a sell when it's already oversold."),
        tags$li("MACD crossover. Buy when MACD crosses above its signal line and sell when it crosses below."),
        tags$li("RSI leaving oversold or overbought. Buy when RSI climbs back over the oversold line and sell when it drops back under the overbought line.")
      ),
      p("Green arrows are buys and orange arrows are sells. Every bar with no arrow is a Hold. I didn't put a label on those because then every bar would have one."),
      p("The box at the top compares following the rule with just holding the stock over the same dates. It buys right at the close of the signal bar, but in real life you only see the signal once that bar is done. It also leaves out trading fees and dividends. So it's only a rough idea."),
      p(class = "text-muted", "This is a school project and not financial advice.")
    )
  })
}

shinyApp(ui, server)
