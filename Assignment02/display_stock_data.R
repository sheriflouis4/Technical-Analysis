# A02: display imported data and moving average charts.
display_stock_data <- function(symbol, result, output_dir = "results") {
  cat("\n---", symbol, "---\n")
  print(head(result$series, 5), row.names = FALSE)
  print(result$statistics, row.names = FALSE)
  write.csv(result$series, file.path(output_dir, paste0(symbol, "_OHLCV.csv")), row.names = FALSE)
  grDevices::png(file.path(output_dir, paste0(symbol, "_Chart.png")),
                 width = 1200, height = 640, res = 120)
  tryCatch({
    d <- result$series
    graphics::plot(d$Date, d$Close, type = "l", col = "#236B8E", lwd = 1.3,
                   main = paste(symbol, "Historical closing price and 20-day SMA"),
                   xlab = "Date", ylab = "Closing price (USD)")
    graphics::lines(d$Date, d$SMA20, col = "#D97706", lwd = 1.7)
    graphics::legend("topleft", c("Close", "20-day SMA"),
                     col = c("#236B8E", "#D97706"), lty = 1, bty = "n")
  }, finally = grDevices::dev.off())
  invisible(result)
}
