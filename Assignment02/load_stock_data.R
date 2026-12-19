# BDA400 A02: retrieve historical OHLCV data for each portfolio symbol.
# AI-assisted draft; review, execute and validate before submission.
load_stock_data <- function(portfolio_file = "portfolio.txt",
                            start_date = "2020-01-01", end_date = "2026-01-01") {
  symbols <- unique(toupper(trimws(readLines(portfolio_file, warn = FALSE))))
  symbols <- symbols[nzchar(symbols)]
  stopifnot(length(symbols) > 0, as.Date(start_date) < as.Date(end_date))
  result <- setNames(vector("list", length(symbols)), symbols)
  for (symbol in symbols) {
    cat("Fetching", symbol, "from Yahoo Finance...\n")
    result[[symbol]] <- tryCatch({
      x <- quantmod::getSymbols(symbol, src = "yahoo", from = start_date,
                                to = end_date, auto.assign = FALSE)
      d <- data.frame(Date = as.Date(zoo::index(x)),
                      Open = as.numeric(quantmod::Op(x)),
                      High = as.numeric(quantmod::Hi(x)),
                      Low = as.numeric(quantmod::Lo(x)),
                      Close = as.numeric(quantmod::Cl(x)),
                      Volume = as.numeric(quantmod::Vo(x)))
      before <- nrow(d)
      d <- d[complete.cases(d), , drop = FALSE]
      d <- d[order(d$Date), , drop = FALSE]
      d <- d[!duplicated(d$Date), , drop = FALSE]
      stopifnot(nrow(d) >= 20, all(d$High >= d$Low),
                all(d$Close > 0), all(d$Volume >= 0),
                !anyDuplicated(d$Date), all(diff(d$Date) > 0))
      cat(symbol, ":", nrow(d), "rows;", before - nrow(d), "excluded;",
          format(min(d$Date)), "to", format(max(d$Date)), "\n")
      d
    }, error = function(e) {
      cat("FETCH ERROR for", symbol, ":", conditionMessage(e), "\n")
      NULL
    })
  }
  if (!all(symbols %in% names(result)) || length(result) != length(symbols) ||
      any(vapply(result, is.null, logical(1)))) {
    stop("One or more symbols failed. Review the fetch error; no replacement data generated.")
  }
  result
}
