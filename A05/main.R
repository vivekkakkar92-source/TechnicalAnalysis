source("load_all.R")
source("workflow.R")
dir.create("outputs", showWarnings = FALSE)
stocks <- load_stocks()
results <- lapply(stocks, add_indicators)
summary <- do.call(rbind, lapply(names(results), function(s) {
  d <- results[[s]]; z <- tail(d, 1)
  fit <- linreg(d$Close, 20, 0)
  data.frame(Symbol = s, Rows = nrow(d), Close = z$Close,
    SMA20 = z$SMA20, EMA20 = z$EMA20, MACD = z$MACD,
    Signal = z$Signal, Histogram = z$Histogram, RSI14 = z$RSI14,
    StochK = z$StochK, StochD = z$StochD,
    PopulationSD = stdev(d$Close), RegressionSlope = fit$slope,
    BuyDecisions = sum(d$Decision == "BUY"),
    SellDecisions = sum(d$Decision == "SELL"),
    OpenPosition = sum(d$Decision == "BUY") > sum(d$Decision == "SELL"))
}))
print(summary, row.names = FALSE, digits = 7)
write.csv(summary, "outputs/summary.csv", row.names = FALSE)
# Illustrative end-date stock screen; not a forecast.
screen <- subset(summary, Close > SMA20 & RSI14 >= 30 & RSI14 <= 70 &
                 Histogram > 0)
write.csv(screen, "outputs/screen.csv", row.names = FALSE)
cat("Screen matches:", if (nrow(screen)) paste(screen$Symbol, collapse=", ")
    else "None", "\n")
for (s in names(results)) {
  d <- results[[s]]
  write.csv(d, file.path("outputs", paste0(s, "_indicators.csv")), row.names=FALSE)
  write.csv(aggregate_bars(stocks[[s]], "weekly"),
            file.path("outputs", paste0(s, "_weekly.csv")), row.names=FALSE)
  write.csv(aggregate_bars(stocks[[s]], "monthly"),
            file.path("outputs", paste0(s, "_monthly.csv")), row.names=FALSE)
  a <- d[d$NextOpenAction != "HOLD", c("Date", "Open", "NextOpenAction")]
  write.csv(a, file.path("outputs", paste0(s, "_orders.csv")), row.names=FALSE)
}
# Explicit source-field/time-period/timeframe examples.
q4 <- load_stocks(from="2015-10-01", to="2015-12-31")
cat("Q4 rows:", sapply(q4, nrow), "\n")
cat("Weekly rows:", sapply(stocks, function(d) nrow(aggregate_bars(d,"weekly"))),"\n")
cat("Monthly rows:", sapply(stocks, function(d) nrow(aggregate_bars(d,"monthly"))),"\n")
cat("AAPL first Open EMA20:", ema(select_price(stocks$AAPL,"Open"),20)[1],"\n")
capture.output(sessionInfo(), file="outputs/sessionInfo.txt")
