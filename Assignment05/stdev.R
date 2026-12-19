# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
stdev <- function(data) {
  stopifnot(is.numeric(data), length(data)>0L)
  mean_value <- sum(data)/length(data)
  diff_values <- data-mean_value
  squared_diff <- diff_values^2
  variance <- sum(squared_diff)/length(data)
  standard_deviation <- sqrt(variance)
  return(standard_deviation)
}
