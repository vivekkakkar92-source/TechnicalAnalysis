# Date filters, OHLCV aggregation, price selection and rule integration.
load_stocks <- function(path = "data", from = "2015-01-01", to = "2015-12-31") {
  from <- as.Date(from); to <- as.Date(to)
  if (is.na(from) || is.na(to) || from > to) stop("Invalid date range")
  symbols <- c("AAPL", "MSFT", "IBM")
  stocks <- setNames(vector("list", length(symbols)), symbols)
  for (s in symbols) {
    d <- read.csv(file.path(path, paste0(s, ".csv")))
    d$Date <- as.Date(d$Date)
    required <- c("Date", "Open", "High", "Low", "Close", "Volume")
    if (!all(required %in% names(d)) || anyNA(d$Date) ||
        anyDuplicated(d$Date)) stop("Invalid OHLCV schema or dates")
    d <- d[order(d$Date), required]
    d <- d[d$Date >= from & d$Date <= to, , drop = FALSE]
    if (!nrow(d) || any(!is.finite(as.matrix(d[-1L]))))
      stop("Empty or invalid price data")
    if (any(d$Low > pmin(d$Open, d$Close) + 1e-6) ||
        any(d$High < pmax(d$Open, d$Close) - 1e-6) ||
        any(d$High < d$Low) || any(d$Low <= 0) || any(d$Volume < 0))
      stop("Invalid OHLCV values")
    rownames(d) <- NULL
    stocks[[s]] <- d
  }
  stocks
}
aggregate_bars <- function(d, timeframe = c("daily", "weekly", "monthly")) {
  timeframe <- match.arg(timeframe)
  if (timeframe == "daily") return(d)
  # Weeks start Monday; each bar is dated at its last observed session.
  key <- if (timeframe == "weekly")
    as.character(d$Date - (as.integer(format(d$Date, "%u")) - 1L)) else
    format(d$Date, "%Y-%m")
  bars <- lapply(unique(key), function(k) {
    g <- d[key == k, , drop = FALSE]
    data.frame(Date = tail(g$Date, 1), Open = g$Open[1],
               High = max(g$High), Low = min(g$Low),
               Close = tail(g$Close, 1), Volume = sum(g$Volume))
  })
  do.call(rbind, bars)
}
select_price <- function(d, field = c("Close", "Open", "High", "Low")) {
  d[[match.arg(field)]]
}
add_indicators <- function(d, field = "Close") {
  x <- select_price(d, field); n <- length(x)
  if (n < 20L) stop("At least 20 bars required for this workflow")
  d$SMA20 <- c(rep(NA_real_, 19), sma(x, 20))
  d$EMA20 <- ema(x, 20)
  m <- macd(x, 12, 26, 9)
  d$MACD <- m$macd_line; d$Signal <- m$signal_line
  d$Histogram <- m$histogram; d$RSI14 <- rsi(x, 14)
  st <- stoch_rsi(x, 14, 3, 3)
  d$StochK <- c(rep(NA_real_, 2), st$k_line)
  d$StochD <- c(rep(NA_real_, 4), st$d_line)
  d$Cross <- crossover(d$MACD, d$Signal)
  d$Crossunder <- crossunder(d$MACD, d$Signal)
  # Long-only event rules, decided after the bar close.
  enter <- d$Cross == "Up" & x > d$SMA20
  exit <- d$Crossunder == "True" | d$RSI14 > 70
  enter[is.na(enter)] <- FALSE; exit[is.na(exit)] <- FALSE
  held <- FALSE; action <- rep("HOLD", n)
  for (i in seq_len(n)) {
    if (!held && enter[i]) { action[i] <- "BUY"; held <- TRUE }
    else if (held && exit[i]) { action[i] <- "SELL"; held <- FALSE }
  }
  d$Decision <- action
  # A close-derived decision becomes eligible at the next session's open.
  d$NextOpenAction <- c("HOLD", head(action, -1L))
  d
}
