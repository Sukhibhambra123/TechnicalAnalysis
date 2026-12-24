# Sukhdeep Bhambra | BDA400 Assignment 5
# Drafted with ChatGPT; review and test before submission.
# Population standard deviation (divide by n, not n - 1).
stdev <- function(data) {
  if (!is.numeric(data) || length(data) == 0L)
    stop("data must be a nonempty numeric vector")
  mean_value <- sum(data) / length(data)
  diff_values <- data - mean_value
  squared_diff <- diff_values ^ 2
  variance <- sum(squared_diff) / length(data)
  standard_deviation <- sqrt(variance)
  return(standard_deviation)
}
