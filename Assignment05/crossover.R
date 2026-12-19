# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
crossover <- function(arr1, arr2) {
  if (length(arr1)!=length(arr2)) stop("Both arrays should have the same length")
  crossover_signals <- rep("None",length(arr1))
  if (length(arr1)>1L) for (i in 2:length(arr1)) {
    if (anyNA(c(arr1[i-1L],arr1[i],arr2[i-1L],arr2[i]))) next
    if (arr1[i]>arr2[i] && arr1[i-1L]<=arr2[i-1L]) {
      crossover_signals[i] <- "Up"
    } else if (arr1[i]<arr2[i] && arr1[i-1L]>=arr2[i-1L]) {
      crossover_signals[i] <- "Down"
    }
  }
  return(crossover_signals)
}
