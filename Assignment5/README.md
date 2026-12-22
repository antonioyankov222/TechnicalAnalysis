# Assignment 5 Technical Indicators

This is my development part of the BDA400 technical analysis project. I wrote all nine indicators myself in base R, no packages. They each get their own file and use the function names from the template.

## Files

| File | What it does |
|---|---|
| sma.R | Simple moving average |
| ema.R | Exponential moving average |
| macd.R | MACD line, signal line and histogram |
| stdev.R | Standard deviation, population formula |
| linreg.R | Straight line fit over the most recent values |
| rsi.R | Relative strength index with Wilder's smoothing |
| stoch_rsi.R | Stochastic RSI with the K and D lines |
| crossover.R | Finds where one series crosses above or below another |
| crossunder.R | Finds where one series drops under another |
| test_indicators.R | Runs every example from the instructions and checks the answers |
| run_indicators.R | Uses the indicators on my portfolio and adds my trading rules |

## How to run

1. Open this folder in RStudio and set the working directory to it.
2. Source `test_indicators.R`. It prints each example and PASS or FAIL for each check. If any check fails it stops with an error.
3. Run `../Assignment2/run_analysis.R` once so the price data is saved in `Assignment2/data`.
4. Set the working directory back to this folder. Running Assignment 2 can move it.
5. Source `run_indicators.R`. It makes a data frame for each stock, prints the signals and saves CSV files and charts in `output`.

macd.R and stoch_rsi.R load ema.R, rsi.R and sma.R by name, so the working directory has to be this folder.

## Filters

At the top of `run_indicators.R` there are four settings. `start_date` and `end_date` pick the time period, `time_frame` can be daily or weekly, and `price_source` picks Close, Open, High or Low. By default it uses every day, daily bars and the close. Step 5 at the end of the script tries weekly bars and June to November with the open price on AAPL, so you can see them working.

You can also use one function on its own.

```r
source("sma.R")
sma(c(10, 12, 15, 20, 18, 22, 25, 24, 21), 3)
```
