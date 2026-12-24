# Sukhdeep Bhambra | BDA400 Assignment 5
# Drafted with ChatGPT; review and test before submission.
# Character labels follow the instructor pseudocode.
crossunder <- function(arr1, arr2) {
  if (!is.numeric(arr1) || !is.numeric(arr2))
    stop("Both arrays must be numeric")
  if (length(arr1) != length(arr2))
    stop("Both arrays should have the same length")
  crossunder_signals <- rep("False", length(arr1))
  if (length(arr1) >= 1L) crossunder_signals[1L] <- "None"
  if (length(arr1) > 1L) {
    for (i in 2:length(arr1)) {
      if (anyNA(c(arr1[i], arr2[i], arr1[i-1L], arr2[i-1L]))) next
      if (arr1[i] < arr2[i] && arr1[i-1L] >= arr2[i-1L])
        crossunder_signals[i] <- "True"
    }
  }
  return(crossunder_signals)
}
