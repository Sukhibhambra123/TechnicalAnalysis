# Sukhdeep Bhambra | BDA400 Assignment 5
# Drafted with ChatGPT; review and test before submission.
# Wilder smoothing: initialize from the first period changes once.
rsi <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0L ||
      !is.numeric(period) || length(period) != 1L ||
      !is.finite(period) || period < 1 || period != floor(period))
    stop("Enter numeric data and a positive integer period")
  n <- length(data)
  rsi_values <- rep(NA_real_, n)
  if (n <= period) return(rsi_values)
  diff_values <- diff(data)
  gains <- pmax(diff_values, 0)
  losses <- pmax(-diff_values, 0)
  avg_gain <- sum(gains[seq_len(period)]) / period
  avg_loss <- sum(losses[seq_len(period)]) / period
  value <- function(gain, loss) {
    if (is.na(gain) || is.na(loss)) return(NA_real_)
    if (loss == 0) return(if (gain == 0) 50 else 100)
    100 - 100 / (1 + gain / loss)
  }
  rsi_values[period + 1L] <- value(avg_gain, avg_loss)
  if (n > period + 1L) {
    for (i in (period + 2L):n) {
      avg_gain <- (avg_gain * (period - 1L) + gains[i - 1L]) / period
      avg_loss <- (avg_loss * (period - 1L) + losses[i - 1L]) / period
      rsi_values[i] <- value(avg_gain, avg_loss)
    }
  }
  return(rsi_values)
}
