# BDA400 Assignment 6 — Technical Analysis using R, Visualization Phase
Sherif Louis | Portfolio: AAPL, MSFT, GOOGL

## Run the dashboard
Install `shiny`, `ggplot2` and `quantmod` if needed. Open RStudio, use `source(file.choose(), chdir=TRUE)` and select `run_A06.R`. This checks the code, writes genuine evidence and opens the dashboard. Alternatively run `shiny::runApp("Assignment06")` from its parent directory.

The app retrieves historical daily OHLCV prices from Yahoo Finance via quantmod (January 2020–December 2025). If retrieval fails, it explicitly identifies the unchanged CSV snapshot retrieved in Assignment 2. Weekly and monthly bars use first open, maximum high, minimum low, last close and summed volume. Dates are labeled by the last trading day of the period. The dashboard filters displayed bars by the chosen date range after computing indicators on the available history. This preserves indicator warm-up.

## Indicator layers and rules
Moving average (20 and 50 bars) lines overlay price; RSI (14) and MACD (12,26,9) use aligned panels with distinct scales. Each can be toggled independently. The Assignment 5 implementations of SMA, EMA, RSI, MACD, crossover and crossunder are reused. Each frequency interprets periods as bars of that frequency. The first valid SMA50 is not itself a crossover. Buy is a cross above, Sell a cross below, Hold otherwise; warm-up is explicitly identified, not actionable. Triangles/text identify Buy and Sell and optional small gray dots identify Hold; the recent-bar table includes the signal. These rules are illustrative and are not validated investment advice. Raw closing prices are not total-return data.

## AI assistance
ChatGPT drafted and organized the R code and validation harness using the provided assignment instructions and Assignment 5 functions, December 19, 2026. The student executed the R scripts and manually exercised the dashboard in Chrome; the resulting log, charts and cropped screenshots are included. No screenshot or execution result is fabricated.

## Execution evidence — December 19, 2026

The supplied RStudio execution log records 19 passed checks: nine symbol/frequency calculations, nine chart/frequency plot builds and a price-only plot with all indicator and annotation switches disabled. Yahoo Finance retrieval succeeded during the test.

- `screenshots/01_AAPL_Daily_Line.png`: AAPL, daily line, all indicators enabled, 250 bars, 3 Buy and 3 Sell events.
- `screenshots/02_MSFT_Weekly_Candlestick.png`: MSFT, weekly candlestick, RSI disabled, 53 bars, 1 Buy and 1 Sell event.
- `screenshots/03_GOOGL_Monthly_Area.png`: GOOGL, monthly area, RSI and MACD disabled, moving averages enabled, 12 bars and no Buy/Sell events.

All three screenshots are genuine browser captures, cropped only to remove unrelated browser/desktop chrome. The date filter is present; the three captured configurations all use 2025. The automated tests also verify a price-only plot. No online deployment was required. A minor display limitation is that the recent-bar table may render Date as its underlying numeric R date; chart axes use calendar labels. The tested app code is unchanged.

The PDF assignment's illustrative ifelse compares MA levels, whereas the prose describes crossing events. The app follows the latter, using a crossover/crossunder event rather than repeating Buy/Sell on every bar. RSI and MACD use aligned panels rather than sharing the USD price scale.
