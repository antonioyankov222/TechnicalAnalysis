# Assignment 6 Portfolio Dashboard

**Name** Antonio Yankov
**Course** BDA400 Data Science Tools and Techniques
**Assignment** Assignment 6. Technical Analysis using R, Visualization Phase
**Repository** [https://github.com/antonioyankov222/TechnicalAnalysis](https://github.com/antonioyankov222/TechnicalAnalysis)

## About the project

This is the last part of my technical analysis project. It's an R Shiny dashboard for the stocks in my portfolio from Assignment 2. It gets the prices from Yahoo Finance with quantmod and draws them with ggplot2.

You pick a stock and the dates you want. Then you can switch to weekly or monthly bars. There are four chart types too. Candlestick is the default but line, area and OHLC bars are there as well.

Moving Averages, RSI and MACD each turn on and off with a checkbox. They use my own indicator functions from Assignment 5. RSI and MACD get their own panels under the price, because their numbers are way smaller than a stock price.

A trading rule marks Buy and Sell bars right on the chart. There are four rules to pick from and you can change their settings. Green arrows are buys and orange arrows are sells. Every bar with no arrow is a Hold. I didn't label those because then every bar would have a label.

If Yahoo doesn't answer, the app uses the prices my Assignment 2 script saved. You can also upload your own CSV. The app throws out rows that make no sense, like a price below zero or a high that's lower than the low.

## Dates and bars

Weekly bars are dated by the Monday of the week and monthly bars by the 1st of the month, like most charting sites. The real last trading day is still used for the Last close box. The Signals tab and the Last signal box use it too, because you only see a weekly or monthly signal once the bar closes.

If your end date is in the middle of a week or month, the last bar isn't done yet. So its signal could still change once the rest of the days come in.

The app cuts off any days after your end date before it makes the bars. So a month that's only half picked only has the days you picked. A week or month that starts before your start date isn't shown. The days before the start date are still used to warm up the indicators though, so the lines don't start empty.

## The backtest box

The box at the top compares following the rule with just holding the stock. It's only a rough idea. It buys at the close of the signal bar, but in real life you only know the signal once that bar is done. It also leaves out trading fees and dividends, and RY.TO pays a pretty big dividend. The Buy and Sell counts are signals, not trades. A Buy can show up when the rule is already holding the stock. And it starts with no shares on your start date, even if the last signal before that was a Buy.

## How to run it

1. Install R and RStudio.
2. Keep the `Assignment2` and `Assignment5` folders next to `Assignment6`. The app reads `Assignment2/portfolio.txt` and six indicator files in `Assignment5`.
3. Open `Assignment6/app.R` in RStudio and click **Run App**. The first run installs shiny, ggplot2 and quantmod if they're missing.

If a setting doesn't work, the app tells you instead of crashing. For example the short MA has to be shorter than the long one. And you need enough bars for the longest period you're actually using. Settings for an indicator you aren't using don't get checked, so they can't block anything.

## What's in the code

`app.R` is split into the same steps as the instructions.

| Section | What it does |
|---|---|
| Step 1 | Loads the packages, gets the prices and cleans them up |
| Step 2 | Daily, weekly and monthly bars, the four chart types and the UI |
| Step 3 | Moving Averages, RSI and MACD that turn on and off |
| Step 4 | The trading rules, Buy and Sell arrows and a quick backtest |
| Server | Puts it all together and updates when you change something |

## Other files

| File | What it is |
|---|---|
| `AntonioYankov_BDA400_A06.docx` | My cover page with a short description and screenshots |
| `screenshots` | Screenshots of the app running |
