# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
ema <- function(data, period) {
  stopifnot(is.numeric(data), length(period)==1L, is.finite(period), period>=1, period==floor(period))
  multiplier <- 2/(period+1)
  ema_values <- numeric(length(data))
  if (!length(data)) return(ema_values)
  ema_values[1L] <- data[1L]
  if (length(data)>1L) for (i in 2:length(data)) {
    ema_values[i] <- (data[i]-ema_values[i-1L])*multiplier+ema_values[i-1L]
  }
  return(ema_values)
}
