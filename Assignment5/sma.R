# Sukhdeep Bhambra | BDA400 Assignment 5
# Drafted with ChatGPT; review and test before submission.
# One arithmetic mean for each complete window.
sma <- function(data, period) {
  if (!is.numeric(data) || !is.numeric(period) || length(period) != 1L ||
      !is.finite(period) || period < 1 || period != floor(period))
    stop("data must be numeric and period must be a positive integer")
  if (length(data) < period)
    stop("Data length should be greater than or equal to the period")
  sma_values <- numeric(length(data) - period + 1L)
  for (i in seq_along(sma_values)) {
    window <- data[i:(i + period - 1L)]
    sma_values[i] <- sum(window) / period
  }
  return(sma_values)
}
