# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
# Run from the Assignment05 directory, or source(file.choose(), chdir=TRUE).
run_assignment_05 <- function() {
  dir.create("results",showWarnings=FALSE)
  log <- file("results/A05_execution_log.txt",open="wt")
  sink(log,split=TRUE)
  on.exit({sink(); close(log)},add=TRUE)
  for (f in c("sma.R","ema.R","macd.R","stdev.R","linreg.R","rsi.R","stoch_rsi.R","crossover.R","crossunder.R")) source(f,local=TRUE)
  eq <- function(a,b) isTRUE(all.equal(a,b,tolerance=1e-8,check.attributes=FALSE))
  check <- function(label,ok) {if (!isTRUE(ok)) stop(paste("FAILED:",label)); cat("PASS:",label,"\n")}
  cat("BDA400 A05 | Nine indicator tests\n")
  check("SMA: known windows",eq(sma(c(2,4,6,8),2),c(3,5,7)))
  check("EMA: hand-checkable seed and recurrence",eq(ema(c(2,4,6),3),c(2,3,4.5)))
  m <- macd(c(2,4,6),1,3,3)
  check("MACD: all three series",eq(m$macd_line,c(0,1,1.5)) && eq(m$signal_line,c(0,.5,1)) && eq(m$histogram,c(0,.5,.5)))
  check("Population stdev: independent sample-SD conversion",eq(stdev(c(2,4,6)),stats::sd(c(2,4,6))*sqrt(2/3)))
  check("Population stdev: constant series",eq(stdev(rep(7,4)),0))
  reg <- linreg(c(3,5,7,9,11),4,1)
  fit <- stats::lm(c(5,7,9)~c(1,2,3))
  check("Linear regression: independent lm check",eq(reg$slope,unname(coef(fit)[2])) && eq(reg$intercept,unname(coef(fit)[1])) && eq(reg$predicted_values,unname(fitted(fit))))
  check("RSI: rising and falling series",all(tail(rsi(1:10,3),7)==100) && all(tail(rsi(10:1,3),7)==0))
  check("RSI: flat series and warm-up",all(is.na(rsi(rep(5,10),3)[1:3])) && all(tail(rsi(rep(5,10),3),7)==50))
  check("RSI: mixed seed per assignment",eq(rsi(c(10,12,11,13),2)[3],40))
  a <- c(1,3,3,1,2); b <- rep(2,5)
  check("Crossover: up and down labels",identical(crossover(a,b),c("None","Up","None","Down","None")))
  check("Crossunder: event labels",identical(crossunder(a,b),c("None","False","False","True","False")))
  check("Crossover: unequal length rejected",inherits(try(crossover(1:2,1:3),silent=TRUE),"try-error"))
  s <- stoch_rsi(c(10,12,11,13,12,15,13,16,14,18),2,2,2)
  check("StochRSI: bounds and dimensions",length(s$k_line)==9 && length(s$d_line)==8 && any(is.finite(s$d_line)) && all(s$k_line[is.finite(s$k_line)]>=0 & s$k_line[is.finite(s$k_line)]<=1))
  check("StochRSI: short input handled",all(is.na(stoch_rsi(1:10,14,3,3)$d_line)))
  cat("\nActual A02 stock data | indicators and event-based rules\n")
  pad <- function(v,n) c(rep(NA_real_,n-length(v)),v)
  summary_rows <- list()
  for (sym in c("AAPL","MSFT","GOOGL")) {
    d <- read.csv(file.path("data",paste0(sym,"_OHLCV.csv")))
    d$Date <- as.Date(d$Date)
    d <- d[order(d$Date),]; x <- d$Close; n <- nrow(d)
    stopifnot(n>=50L,all(is.finite(x)),!anyDuplicated(d$Date))
    d$SMA20 <- pad(sma(x,20),n); d$SMA50 <- pad(sma(x,50),n)
    d$EMA20 <- ema(x,20)
    mm <- macd(x,12,26,9); d$MACD <- mm$macd_line; d$MACDSignal <- mm$signal_line; d$MACDHistogram <- mm$histogram
    d$RSI14 <- rsi(x,14); ss <- stoch_rsi(x,14,3,3)
    d$StochK <- pad(ss$k_line,n); d$StochD <- pad(ss$d_line,n)
    d$Signal <- ifelse(crossover(d$SMA20,d$SMA50)=="Up","Buy",ifelse(crossunder(d$SMA20,d$SMA50)=="True","Sell","Hold"))
    d$Signal[is.na(d$SMA50)] <- "Unavailable"
    d$PopulationSD20 <- pad(vapply(seq_len(n-19L),function(i) stdev(x[i:(i+19L)]),numeric(1)),n)
    lr <- linreg(x,20,0)
    d$Regression20 <- pad(lr$predicted_values,n)
    check(paste(sym,"SMA independent A02 comparison"),eq(d$SMA20,read.csv(file.path("data",paste0(sym,"_OHLCV.csv")))$SMA20))
    check(paste(sym,"MACD identity and RSI range"),eq(d$MACD-d$MACDSignal,d$MACDHistogram) && all(d$RSI14[is.finite(d$RSI14)]>=0 & d$RSI14[is.finite(d$RSI14)]<=100))
    # Example date and indicator filters; no retrospective StochRSI signal.
    recent <- d[d$Date>=as.Date("2025-01-01"),]
    selected <- recent[!is.na(recent$SMA50) & recent$Close>recent$SMA50,]
    write.csv(d,file.path("results",paste0(sym,"_indicators.csv")),row.names=FALSE)
    write.csv(selected,file.path("results",paste0(sym,"_2025_above_SMA50.csv")),row.names=FALSE)
    summary_rows[[sym]] <- data.frame(Symbol=sym,Rows=n,LatestClose=tail(x,1),SMA20=tail(d$SMA20,1),EMA20=tail(d$EMA20,1),RSI14=tail(d$RSI14,1),PopulationSD=stdev(x),RegressionSlope=lr$slope,Buy=sum(d$Signal=="Buy"),Sell=sum(d$Signal=="Sell"),FilteredRows=nrow(selected))
  }
  summary_table <- do.call(rbind,summary_rows)
  print(summary_table,row.names=FALSE)
  write.csv(summary_table,"results/indicator_summary.csv",row.names=FALSE)
  cat("\nA05 EXECUTION COMPLETE: all checks passed.\n")
  invisible(summary_table)
}
run_assignment_05()
if (file.exists("A05_execution_evidence.zip")) unlink("A05_execution_evidence.zip")
utils::zip("A05_execution_evidence.zip",files="results")
cat("Evidence ZIP:",file.path(getwd(),"A05_execution_evidence.zip"),"\n")
