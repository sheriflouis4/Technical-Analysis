# Sherif Louis | BDA400 Assignment 6 | Visualization Phase
# AI assistance: ChatGPT drafted the dashboard, adapting the Assignment 5 functions.
# Student execution and review required; historical educational illustration only.

# STEP 1: Data collection and setup
library(shiny)
library(ggplot2)
library(quantmod)
app_dir <- normalizePath('.', mustWork=TRUE)
tickers <- c('AAPL', 'MSFT', 'GOOGL')
start_history <- as.Date('2020-01-01')
end_history <- as.Date('2025-12-31')
read_snapshot <- function(symbol) {
  d <- read.csv(file.path(app_dir, 'data', paste0(symbol, '_OHLCV.csv')))
  d$Date <- as.Date(d$Date)
  d[, c('Date','Open','High','Low','Close','Volume')]
}
check_prices <- function(d) {
  stopifnot(nrow(d)>0, !anyNA(d), !anyDuplicated(d$Date),
    all(diff(d$Date)>0), all(d$High>=pmax(d$Open,d$Close,d$Low)),
    all(d$Low<=pmin(d$Open,d$Close)), all(d$Close>0), all(d$Volume>=0))
  d
}
fetch_prices <- function(symbol) {
  tryCatch({
    x <- quantmod::getSymbols(symbol, src='yahoo', from=start_history,
      to=end_history+1, auto.assign=FALSE)
    d <- data.frame(Date=as.Date(zoo::index(x)), Open=as.numeric(Op(x)),
      High=as.numeric(Hi(x)), Low=as.numeric(Lo(x)), Close=as.numeric(Cl(x)),
      Volume=as.numeric(Vo(x)))
    d <- check_prices(d)
    list(data=d, source='Yahoo Finance | retrieved in this session')
  }, error=function(e) {
    list(data=check_prices(read_snapshot(symbol)),
      source=paste('Yahoo Finance | saved Assignment 2 snapshot; live fetch failed:', conditionMessage(e)))
  })
}
aggregate_prices <- function(d, timeframe) {
  if (timeframe=='Daily') return(d)
  key <- if (timeframe=='Weekly') format(d$Date, '%G-%V') else format(d$Date,'%Y-%m')
  groups <- split(seq_len(nrow(d)), key)
  out <- do.call(rbind, lapply(groups, function(i) {
    data.frame(Date=tail(d$Date[i],1), Open=d$Open[i[1]], High=max(d$High[i]),
      Low=min(d$Low[i]), Close=tail(d$Close[i],1), Volume=sum(d$Volume[i]))
  }))
  out <- out[order(out$Date),]; rownames(out) <- NULL; check_prices(out)
}

# STEP 3: Indicator functions reused verbatim from Assignment 5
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

# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
crossover <- function(arr1, arr2) {
  if (length(arr1)!=length(arr2)) stop("Both arrays should have the same length")
  crossover_signals <- rep("None",length(arr1))
  if (length(arr1)>1L) for (i in 2:length(arr1)) {
    if (anyNA(c(arr1[i-1L],arr1[i],arr2[i-1L],arr2[i]))) next
    if (arr1[i]>arr2[i] && arr1[i-1L]<=arr2[i-1L]) {
      crossover_signals[i] <- "Up"
    } else if (arr1[i]<arr2[i] && arr1[i-1L]>=arr2[i-1L]) {
      crossover_signals[i] <- "Down"
    }
  }
  return(crossover_signals)
}

# BDA400 A05 | Sherif Louis | 2026-12-19
# AI assistance: ChatGPT drafted the implementation from the supplied pseudocode.
# Student must execute, inspect and verify the results before submission.
crossunder <- function(arr1, arr2) {
  if (length(arr1)!=length(arr2)) stop("Both arrays should have the same length")
  crossunder_signals <- rep("False",length(arr1))
  if (length(arr1)) crossunder_signals[1L] <- "None"
  if (length(arr1)>1L) for (i in 2:length(arr1)) {
    if (anyNA(c(arr1[i-1L],arr1[i],arr2[i-1L],arr2[i]))) next
    if (arr1[i]<arr2[i] && arr1[i-1L]>=arr2[i-1L]) crossunder_signals[i] <- "True"
  }
  return(crossunder_signals)
}

# Align compact SMA output to the original trading dates.
aligned_sma <- function(x,n) {
  if (length(x)<n) return(rep(NA_real_,length(x)))
  c(rep(NA_real_,n-1L),sma(x,n))
}
add_indicators <- function(d) {
  d$SMA20 <- aligned_sma(d$Close,20)
  d$SMA50 <- aligned_sma(d$Close,50)
  d$RSI <- rsi(d$Close,14)
  m <- macd(d$Close,12,26,9)
  d$MACD <- m$macd_line; d$MACDSignal <- m$signal_line; d$Histogram <- m$histogram
  # STEP 4: event-based crossover rules; no future observations used.
  up <- crossover(d$SMA20,d$SMA50)=='Up'
  down <- crossunder(d$SMA20,d$SMA50)=='True'
  d$Signal <- ifelse(up,'Buy',ifelse(down,'Sell','Hold'))
  d$Ready <- !is.na(d$SMA50)
  d
}
visible_prices <- function(d, dates) d[d$Date>=as.Date(dates[1]) & d$Date<=as.Date(dates[2]),,drop=FALSE]

# STEP 2: Visualization and indicator layers; same date axis for every panel.
make_chart <- function(d, symbol, timeframe, chart, indicators, annotate=TRUE, holds=TRUE) {
  panels <- c('Price (USD)', if ('RSI' %in% indicators) 'RSI (0-100)', if ('MACD' %in% indicators) 'MACD (USD)')
  panel <- function(x, label) { x$Panel <- factor(rep(label,nrow(x)),levels=panels); x }
  price <- panel(d,'Price (USD)')
  p <- ggplot()
  if (chart=='Line') p <- p + geom_line(data=price,aes(Date,Close),colour='#173b63',linewidth=.65)
  if (chart=='Area') p <- p + geom_area(data=price,aes(Date,Close),fill='#9fc7e4',alpha=.65) +
    geom_line(data=price,aes(Date,Close),colour='#173b63',linewidth=.5)
  if (chart=='Candlestick') {
    w <- switch(timeframe, Daily=.65, Weekly=4.5, Monthly=19)
    price$Direction <- ifelse(price$Close>=price$Open,'#16806b','#bd4a49')
    p <- p + geom_segment(data=price,aes(x=Date,xend=Date,y=Low,yend=High,colour=Direction),linewidth=.45) +
      geom_rect(data=price,aes(xmin=Date-w/2,xmax=Date+w/2,ymin=pmin(Open,Close),ymax=pmax(Open,Close),fill=Direction),alpha=.85) +
      scale_colour_identity() + scale_fill_identity()
  }
  if ('Moving Averages' %in% indicators) p <- p +
    geom_line(data=price,aes(Date,SMA20),colour='#dc8b20',linewidth=.75,na.rm=TRUE) +
    geom_line(data=price,aes(Date,SMA50),colour='#8056a6',linewidth=.75,na.rm=TRUE)
  if (annotate) {
    h <- price[price$Signal=='Hold' & price$Ready,,drop=FALSE]
    b <- price[price$Signal=='Buy',,drop=FALSE]; s <- price[price$Signal=='Sell',,drop=FALSE]
    if (holds) p <- p + geom_point(data=h,aes(Date,Close),colour='#75808a',size=.7,alpha=.45)
    p <- p + geom_point(data=b,aes(Date,Close),shape=24,fill='#16806b',colour='#126855',size=3) +
      geom_point(data=s,aes(Date,Close),shape=25,fill='#bd4a49',colour='#a83838',size=3) +
      geom_text(data=b,aes(Date,Close,label=Signal),colour='#126855',vjust=-1,size=3,check_overlap=TRUE) +
      geom_text(data=s,aes(Date,Close,label=Signal),colour='#a83838',vjust=2,size=3,check_overlap=TRUE)
  }
  if ('RSI' %in% indicators) {
    rr <- panel(d,'RSI (0-100)')
    lims <- panel(data.frame(Level=c(0,30,70,100)),'RSI (0-100)')
    p <- p + geom_hline(data=lims,aes(yintercept=Level),colour='#b8c2cc',linetype='dashed') +
      geom_line(data=rr,aes(Date,RSI),colour='#8056a6',linewidth=.65,na.rm=TRUE)
  }
  if ('MACD' %in% indicators) {
    mm <- panel(d,'MACD (USD)')
    p <- p + geom_col(data=mm,aes(Date,Histogram),fill='#b9c9d8',width=switch(timeframe,Daily=.8,Weekly=5,Monthly=22)) +
      geom_line(data=mm,aes(Date,MACD),colour='#173b63',linewidth=.6) +
      geom_line(data=mm,aes(Date,MACDSignal),colour='#dc8b20',linewidth=.6)
  }
  p + facet_grid(Panel~.,scales='free_y') + scale_x_date(date_labels='%b %Y') +
    labs(title=paste(symbol, '|', timeframe, chart),x=NULL,y=NULL,
      subtitle='Price: blue / SMA20: amber / SMA50: purple | MACD: blue / signal: amber',
      caption='Buy: green triangle | Sell: red triangle | Hold: gray dot (when enabled). Historical educational analysis.') +
    theme_minimal(base_size=12) + theme(panel.grid.minor=element_blank(),
      strip.text.y=element_text(angle=0,face='bold',size=9),plot.title=element_text(face='bold'),
      plot.subtitle=element_text(size=10),plot.caption=element_text(size=9),panel.spacing=grid::unit(1,'lines'))
}

# STEP 2: Shiny interface and reactive inputs
ui <- fluidPage(
  tags$head(tags$style(HTML('body{background:#f5f7fa;color:#21364a} .well{background:white;border-color:#dce4ed} .metric{background:white;border:1px solid #dce4ed;border-radius:6px;padding:12px;margin-bottom:12px} .metric h3{margin:0;color:#173b63}'))),
  titlePanel('Portfolio technical analysis | BDA400 A06'),
  p('Sherif Louis • Historical data 2020–2025 • Educational analysis, not trading advice'),
  sidebarLayout(sidebarPanel(width=3,
    selectInput('symbol','Stock symbol',tickers),
    dateRangeInput('date_range','Date range',start='2025-01-01',end=end_history,min=start_history,max=end_history),
    selectInput('time_frame','Time frame',c('Daily','Weekly','Monthly')),
    radioButtons('chart_type','Chart type',c('Line','Candlestick','Area')),
    checkboxGroupInput('technical_indicators','Indicator overlays',c('Moving Averages','RSI','MACD'),selected=c('Moving Averages','RSI','MACD')),
    checkboxInput('annotate','Show trading signals',TRUE),
    checkboxInput('holds','Show Hold dots',TRUE),
    actionButton('refresh','Refresh Yahoo Finance'),
    hr(),helpText('Signals: SMA20 crosses SMA50. Cross above = Buy; below = Sell; otherwise Hold. Warm-up bars have no actionable signal.'),
    helpText('Periods follow the selected frequency: days, weeks or months. Indicators use earlier history before the selected window.')
  ),mainPanel(width=9,
    textOutput('source'),br(),
    fluidRow(column(4,div(class='metric',textOutput('close_label'),h3(textOutput('last_close')))),
             column(4,div(class='metric','Buy / Sell events',h3(textOutput('events')))),
             column(4,div(class='metric','Bars in selected window',h3(textOutput('bars'))))),
    plotOutput('stock_chart',height='560px'),
    h4('Most recent bars and rule outputs'),tableOutput('recent'),
    helpText('Hold is the default when there is no crossover; warm-up rows are identified separately. Historical raw closing prices are not total-return series.')
  ))
)
initial_data <- NULL
server <- function(input,output,session) {
  cache <- new.env(parent=emptyenv())
  source_data <- reactive({
    symbol <- req(input$symbol); refresh <- input$refresh
    key <- paste(symbol,refresh,sep='_')
    if (!exists(key,envir=cache,inherits=FALSE)) {
      value <- if (symbol=='AAPL' && identical(as.integer(refresh),0L) && !is.null(initial_data)) initial_data else fetch_prices(symbol)
      assign(key,value,envir=cache)
    }
    get(key,envir=cache,inherits=FALSE)
  })
  calculated <- reactive({ add_indicators(aggregate_prices(source_data()$data,req(input$time_frame))) })
  selected <- reactive({
    dates <- req(input$date_range)
    validate(need(length(dates)==2 && all(!is.na(dates)) && dates[1]<=dates[2],'Choose a valid date range.'))
    d <- visible_prices(calculated(),dates)
    validate(need(nrow(d)>0,'No trading bars in selected date range.'))
    d
  })
  output$source <- renderText(source_data()$source)
  output$close_label <- renderText(paste(input$symbol,'latest visible close'))
  output$last_close <- renderText(sprintf('$%.2f',tail(selected()$Close,1)))
  output$events <- renderText(paste(sum(selected()$Signal=='Buy'),sum(selected()$Signal=='Sell'),sep=' / '))
  output$bars <- renderText(nrow(selected()))
  output$stock_chart <- renderPlot(make_chart(selected(),input$symbol,input$time_frame,input$chart_type,input$technical_indicators,input$annotate,input$holds))
  output$recent <- renderTable({
    d <- tail(selected(),8); d$Signal[!d$Ready] <- 'Hold (warm-up)'
    d[,c('Date','Open','High','Low','Close','SMA20','SMA50','RSI','MACD','Signal')]
  },digits=2,rownames=FALSE)
}
shinyApp(ui,server)
