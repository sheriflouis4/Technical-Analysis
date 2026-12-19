# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
rsi <- function(data, period) {
  stopifnot(is.numeric(data), length(period)==1L, is.finite(period), period>=1, period==floor(period))
  rsi_values <- rep(NA_real_,length(data))
  if (length(data)<=period) return(rsi_values)
  diff_values <- diff(data)
  gains <- pmax(diff_values,0)
  losses <- pmax(-diff_values,0)
  avg_gain <- mean(gains[seq_len(period)])
  avg_loss <- mean(losses[seq_len(period)])
  # The supplied loop starts at period+1 and updates the seed immediately.
  for (i in (period+1L):length(data)) {
    avg_gain <- (avg_gain*(period-1)+gains[i-1L])/period
    avg_loss <- (avg_loss*(period-1)+losses[i-1L])/period
    rsi_values[i] <- if (is.na(avg_gain) || is.na(avg_loss)) NA_real_ else
      if (avg_gain==0 && avg_loss==0) 50 else if (avg_loss==0) 100 else
        100-100/(1+avg_gain/avg_loss)
  }
  return(rsi_values)
}
