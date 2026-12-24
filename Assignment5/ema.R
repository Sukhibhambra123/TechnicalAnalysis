# Sukhdeep Bhambra | BDA400 Assignment 5
# Drafted with ChatGPT; review and test before submission.
ema <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0L ||
      !is.numeric(period) || length(period) != 1L ||
      !is.finite(period) || period < 1 || period != floor(period))
    stop("Enter numeric data and a positive integer period")
  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))
  ema_values[1L] <- data[1L]
  if (length(data) > 1L) {
    for (i in 2:length(data)) {
      ema_values[i] <- ema_values[i - 1L] +
        multiplier * (data[i] - ema_values[i - 1L])
    }
  }
  return(ema_values)
}
