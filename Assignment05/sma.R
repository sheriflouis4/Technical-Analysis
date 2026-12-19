# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
sma <- function(data, period) {
  stopifnot(is.numeric(data), length(period)==1L, is.finite(period), period>=1, period==floor(period))
  if (length(data)<period) stop("Data length should be greater than or equal to the period")
  # Compact output: one value per full window.
  sma_values <- numeric(length(data)-period+1L)
  for (i in seq_along(sma_values)) {
    sma_values[i] <- sum(data[i:(i+period-1L)])/period
  }
  return(sma_values)
}
