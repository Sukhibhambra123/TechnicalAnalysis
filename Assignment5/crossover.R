# Sukhdeep Bhambra | BDA400 Assignment 5
# Drafted with ChatGPT; review and test before submission.
# Label changes in the relative position of two numeric series.
crossover <- function(arr1, arr2) {
  if (!is.numeric(arr1) || !is.numeric(arr2))
    stop("Both arrays must be numeric")
  if (length(arr1) != length(arr2))
    stop("Both arrays should have the same length")
  crossover_signals <- rep("None", length(arr1))
  if (length(arr1) > 1L) {
    for (i in 2:length(arr1)) {
      if (anyNA(c(arr1[i], arr2[i], arr1[i-1L], arr2[i-1L]))) next
      if (arr1[i] > arr2[i] && arr1[i-1L] <= arr2[i-1L]) {
        crossover_signals[i] <- "Up"
      } else if (arr1[i] < arr2[i] && arr1[i-1L] >= arr2[i-1L]) {
        crossover_signals[i] <- "Down"
      }
    }
  }
  return(crossover_signals)
}
