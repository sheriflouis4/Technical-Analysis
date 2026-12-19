# A02: descriptive statistics for closing prices (not the R storage-mode function).
statistical_mode <- function(x) {
  values <- sort(unique(x[is.finite(x)]))
  if (!length(values)) return(NA_character_)
  counts <- tabulate(match(x[is.finite(x)], values), nbins = length(values))
  if (max(counts) == 1L) return("No repeated value")
  paste(format(values[counts == max(counts)], digits = 10, trim = TRUE), collapse = "; ")
}
calculate_statistics <- function(stock_data, period = 20L) {
  x <- stock_data$Close
  stopifnot(is.numeric(x), all(is.finite(x)), length(x) >= period, period >= 1L)
  # Trailing arithmetic moving average; first period-1 observations are undefined.
  ma <- as.numeric(stats::filter(x, rep(1 / period, period), sides = 1))
  summary <- data.frame(Observations = length(x), Mean = mean(x),
                        Mode = statistical_mode(x), Median = median(x),
                        Standard_Deviation = sd(x), Latest_SMA20 = tail(ma, 1),
                        stringsAsFactors = FALSE)
  # Independent check of latest moving average using arithmetic on the last 20 prices.
  stopifnot(isTRUE(all.equal(tail(ma, 1), sum(tail(x, period)) / period)),
            isTRUE(all.equal(summary$Standard_Deviation,
                              sqrt(sum((x - mean(x))^2) / (length(x) - 1)))))
  stock_data$SMA20 <- ma
  list(statistics = summary, series = stock_data)
}
