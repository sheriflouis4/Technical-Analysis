# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
macd <- function(data, short_period, long_period, signal_period) {
  # Source ema.R first.
  short_ema <- ema(data, short_period)
  long_ema <- ema(data, long_period)
  macd_line <- short_ema-long_ema
  signal_line <- ema(macd_line, signal_period)
  histogram <- macd_line-signal_line
  result <- list(macd_line=macd_line, signal_line=signal_line, histogram=histogram)
  return(result)
}
