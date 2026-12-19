# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
stoch_rsi <- function(data, period, k_period, d_period) {
  # Source sma.R and rsi.R first. Global RSI range follows the template;
  # this retrospective indicator must not be used as a causal trading signal.
  stopifnot(length(k_period)==1L,is.finite(k_period),k_period>=1,k_period==floor(k_period),
            length(d_period)==1L,is.finite(d_period),d_period>=1,d_period==floor(d_period))
  rsi_values <- rsi(data,period)
  k_values <- rep(NA_real_,length(rsi_values))
  valid <- is.finite(rsi_values)
  if (any(valid)) {
    min_rsi <- min(rsi_values[valid]); max_rsi <- max(rsi_values[valid])
    k_values[valid] <- if (max_rsi==min_rsi) 0.5 else
      (rsi_values[valid]-min_rsi)/(max_rsi-min_rsi)
  }
  k_line <- if (length(k_values)>=k_period) sma(k_values,k_period) else numeric(0)
  d_line <- if (length(k_line)>=d_period) sma(k_line,d_period) else numeric(0)
  result <- list(k_line=k_line,d_line=d_line)
  return(result)
}
