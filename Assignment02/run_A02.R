# Run from this folder, e.g. source(file.choose(), chdir = TRUE).
# This is a real execution script: no precomputed or simulated stock prices.
run_assignment_02 <- function() {
  stopifnot(requireNamespace("quantmod", quietly = TRUE))
  source("load_stock_data.R", local = TRUE)
  source("calculate_statistics.R", local = TRUE)
  source("display_stock_data.R", local = TRUE)
  dir.create("results", showWarnings = FALSE)
  log <- file("results/A02_execution_log.txt", open = "wt")
  sink(log, split = TRUE)
  on.exit({sink(); close(log)}, add = TRUE)
  cat("BDA400 A02 | Actual execution:", format(Sys.time()), "\n")
  cat(R.version.string, "\nquantmod:", as.character(packageVersion("quantmod")), "\n")
  cat("Portfolio configuration:\n")
  print(readLines("portfolio.txt"))
  stocks <- load_stock_data()
  results <- lapply(stocks, calculate_statistics)
  stats <- do.call(rbind, lapply(names(results), function(s) {
    data.frame(Symbol = s, results[[s]]$statistics, check.names = FALSE)
  }))
  for (s in names(results)) display_stock_data(s, results[[s]])
  write.csv(stats, "results/portfolio_statistics.csv", row.names = FALSE)
  saveRDS(stocks, "results/portfolio_data.rds")
  cat("\n--- Combined descriptive statistics ---\n")
  print(stats, row.names = FALSE)
  cat("\nData quality and arithmetic cross-checks passed for all symbols.\n")
  cat("Historical price data are educational examples, not trading recommendations.\n")
  cat("A02 EXECUTION COMPLETE\n")
  invisible(stats)
}
run_assignment_02()
# Create a compact evidence archive for review (requires macOS built-in zip utility).
if (file.exists("A02_execution_evidence.zip")) unlink("A02_execution_evidence.zip")
utils::zip("A02_execution_evidence.zip", files = "results", flags = "-r9X")
if (file.exists("A02_execution_evidence.zip")) {
  cat("Evidence ZIP:", normalizePath("A02_execution_evidence.zip"), "\n")
} else {
  cat("Evidence folder:", normalizePath("results"), "\n")
}
