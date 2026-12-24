# BDA400 Assignment 5 — Technical Analysis using R, Development Phase

Student: Sukhdeep Bhambra

## Run the draft
Extract the ZIP, open Assignment5, and set RStudio's working directory to that folder.
In the Console, run `source("test_indicators.R")`. The script prints a result for each
indicator and writes test_results.txt. No extra R packages are needed. Review each
function and compare a small example with an independent hand calculation.

## Course-specific choices to verify
- SMA: shortened vector containing full windows; EMA: starts with the first observation.
- MACD: named list of difference, signal and histogram.
- stdev: population divisor n (not n-1).
- linreg: preserves the given start/end index formulas, which may select an unusual window.
- RSI: initializes once using the first period changes, then applies Wilder smoothing.
  The pseudocode appears to repeat the last initial change; this draft avoids that
  double-count. It returns NA during warm-up and 50 for a flat series.
- StochRSI: uses whole-series finite RSI min/max as specified in the pseudocode,
  although standard rolling versions differ. Constant RSI gives NA. The example
  period 14 with only 10 observations has insufficient data; tests use period 3.
- crossover/crossunder: character labels follow pseudocode rather than the prose
  description of Boolean output. Confirm with instructor's test file if available.

## AI disclosure
ChatGPT drafted the code, test plan and README. Review, run, record and verify
the results before submission. No instructor-provided test file has been located.
This draft uses synthetic example values only; the previous stock dataset and
repository link should be confirmed before packaging the final report.
