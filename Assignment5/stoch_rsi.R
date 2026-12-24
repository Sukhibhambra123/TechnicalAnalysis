# Sukhdeep Bhambra | BDA400 Assignment 5
# Drafted with ChatGPT; review and test before submission.
# Requires sma.R and rsi.R. Normalize over the whole available RSI vector
# as specified in the course pseudocode, not a rolling lookback.
stoch_rsi <- function(data, period, k_period, d_period) {
  valid_period <- function(p) {
    is.numeric(p) && length(p) == 1L && is.finite(p) &&
      p >= 1L && p == floor(p)
  }
  if (!valid_period(k_period) || !valid_period(d_period))
    stop("k_period and d_period must be positive integers")
  rsi_values <- rsi(data, period)
  k_values <- rep(NA_real_, length(rsi_values))
  available <- !is.na(rsi_values)
  if (any(available)) {
    min_rsi <- min(rsi_values[available])
    max_rsi <- max(rsi_values[available])
    if (max_rsi > min_rsi)
      k_values[available] <- (rsi_values[available] - min_rsi) / (max_rsi - min_rsi)
  }
  k_line <- if (length(k_values) >= k_period) sma(k_values, k_period) else numeric(0)
  d_line <- if (length(k_line) >= d_period) sma(k_line, d_period) else numeric(0)
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
