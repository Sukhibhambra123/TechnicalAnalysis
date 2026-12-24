# BDA400 Assignment 6 — Visualization Phase
Student: Sukhdeep Bhambra

## Run
Open RStudio. Install missing packages with:
```r
needed <- c("shiny", "ggplot2", "quantmod")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing)
```
Change the working directory to the extracted Assignment6 folder.
Run `shiny::runApp(".")`.

## Verify
1. Confirm Yahoo Finance loads a historical 2023 series for AAPL.
2. Change the symbol and the date range; select Weekly and Monthly.
3. Select Line, Candlestick, and Area. Toggle each indicator independently.
4. Turn on and off historical crossover annotations and Hold labels.
5. Capture the actual dashboard in RStudio or its browser window.
Record failures honestly; an internet connection to Yahoo Finance is required.

## Implementation notes
The prior SMA, EMA, MACD and RSI function drafts are reused in app.R.
Moving averages overlay the price chart. RSI and MACD have separate scales in
the same faceted plot so the units remain interpretable. Data are aggregated
as first open, max high, min low, last close and total volume before indicators.
The closed 2023 display window is for retrospective classroom visualization,
with pre-2023 warmup observations. Historical Buy/Sell labels mark actual
20/50-period crossovers rather than labels for every observation above/below.
Hold identifies no crossing and unavailable indicates inadequate warmup. The
app does not execute trades or make current recommendations.

AI assistance: ChatGPT drafted the code and instructions. The app itself
has not been run in this workspace. Run and verify it in RStudio before submission.
