# BDA400 Assignment 5 | Sukhdeep Bhambra
# AI-assisted test plan. Run in RStudio from this directory.
# Tests use synthetic values, not actual stock orders or investment decisions.
run_tests <- function() {
  scripts <- c("sma", "ema", "macd", "stdev", "linreg", "rsi",
               "stoch_rsi", "crossover", "crossunder")
  for (name in scripts) source(paste0(name, ".R"), local = TRUE)
  equal <- function(actual, expected) isTRUE(all.equal(actual, expected,
                                                        tolerance = 1e-8))
  checks <- list(
    SMA = function() stopifnot(equal(sma(c(1, 2, 3, 4), 2), c(1.5, 2.5, 3.5))),
    EMA = function() stopifnot(equal(ema(c(2, 4, 6), 3), c(2, 3, 4.5))),
    MACD = function() {
      v <- macd(rep(10, 8), 3, 5, 2)
      stopifnot(equal(v$macd_line, rep(0, 8)),
                equal(v$signal_line, rep(0, 8)),
                equal(v$histogram, rep(0, 8)))
    },
    STDEV = function() stopifnot(equal(stdev(c(1, 3)), 1)),
    LINREG = function() {
      v <- linreg(c(2, 4, 6, 8), 3, 0)
      stopifnot(equal(v$slope, 2), equal(v$intercept, 0),
                equal(v$predicted_values, c(2, 4, 6, 8)))
    },
    RSI = function() {
      v <- rsi(1:6, 3)
      stopifnot(all(is.na(v[1:3])), equal(v[4:6], rep(100, 3)),
                equal(rsi(6:1, 3)[4:6], rep(0, 3)),
                equal(rsi(rep(4, 6), 3)[4:6], rep(50, 3)))
    },
    STOCH_RSI = function() {
      v <- stoch_rsi(c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62), 3, 2, 2)
      stopifnot(length(v$k_line) == 9, length(v$d_line) == 8,
                any(is.finite(v$k_line)), any(is.finite(v$d_line)),
                all(v$k_line[is.finite(v$k_line)] >= 0),
                all(v$k_line[is.finite(v$k_line)] <= 1))
    },
    CROSSOVER = function() stopifnot(identical(
      crossover(c(1, 3, 1), c(2, 2, 2)), c("None", "Up", "Down"))),
    CROSSUNDER = function() stopifnot(identical(
      crossunder(c(1, 3, 1), c(2, 2, 2)), c("None", "False", "True")))
  )
  report <- c("BDA400 Assignment 5 - synthetic tests", R.version.string,
              paste("Run date:", Sys.Date()), "")
  for (name in names(checks)) {
    status <- tryCatch({ checks[[name]](); "PASS" },
                       error = function(e) paste("FAIL:", conditionMessage(e)))
    report <- c(report, paste(name, status, sep = ": "))
  }
  writeLines(report, "test_results.txt")
  cat(paste(report, collapse = "\n"), "\n")
}
run_tests()
