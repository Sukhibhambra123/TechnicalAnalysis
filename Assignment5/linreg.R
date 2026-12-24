# Sukhdeep Bhambra | BDA400 Assignment 5
# Drafted with ChatGPT; review and test before submission.
# Use the start and end indexes exactly as in the supplied pseudocode.
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  if (!is.numeric(regressionSource) || length(regressionSource) == 0L)
    stop("regressionSource must be a nonempty numeric vector")
  if (!is.numeric(regressionLength) || length(regressionLength) != 1L ||
      !is.finite(regressionLength) || regressionLength < 2 ||
      regressionLength != floor(regressionLength))
    stop("regressionLength must be an integer of at least 2")
  if (!is.numeric(regressionOffset) || length(regressionOffset) != 1L ||
      !is.finite(regressionOffset) || regressionOffset < 0 ||
      regressionOffset != floor(regressionOffset))
    stop("regressionOffset must be a nonnegative integer")
  n <- length(regressionSource)
  if (regressionLength > n)
    stop("regressionLength cannot be greater than the number of elements in regressionSource")
  if (regressionOffset >= regressionLength)
    stop("regressionOffset must be less than regressionLength")
  start_index <- max(1, n - regressionLength + regressionOffset)
  end_index <- min(n, n - regressionOffset)
  if (end_index - start_index + 1L < 2L)
    stop("The selected regression window needs at least two values")
  source_subset <- regressionSource[start_index:end_index]
  index_values <- seq_along(source_subset)
  mean_index <- sum(index_values) / length(index_values)
  mean_source <- sum(source_subset) / length(source_subset)
  numerator <- sum((index_values - mean_index) * (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)
  slope <- numerator / denominator
  intercept <- mean_source - slope * mean_index
  predicted_values <- slope * index_values + intercept
  result <- list(slope = slope, intercept = intercept,
                 predicted_values = predicted_values)
  return(result)
}
