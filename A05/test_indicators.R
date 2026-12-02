source("load_all.R")
source("workflow.R")
count <- 0L
check <- function(label, condition) {
  if (!isTRUE(condition)) stop(paste("FAIL:", label))
  count <<- count + 1L
  cat(sprintf("PASS %02d: %s\n", count, label))
}
near <- function(x,y) isTRUE(all.equal(x,y,tolerance=1e-10,check.attributes=FALSE))
fails <- function(expr) inherits(try(expr, silent=TRUE), "try-error")
x <- c(10,12,15,20,18,22,25,24,21)
check("SMA known windows", near(sma(x,3), c(37,47,53,60,65,71,70)/3))
check("SMA full-window boundary", near(sma(x,9), sum(x)/9))
check("SMA period one", near(sma(x,1), x))
check("SMA invalid periods", fails(sma(x,10)) && fails(sma(x,0)) && fails(sma(x,2.5)))
check("SMA missing window propagation", near(sma(c(1,NA,3,4),2),c(NA,NA,3.5)))
check("EMA known recurrence", near(ema(c(10,12,15),3),c(10,11,13)))
check("EMA period one and singleton", near(ema(x,1),x) && ema(8,20)==8)
check("EMA rejects missing input", fails(ema(c(1,NA),3)))
m <- macd(c(100,105,110),3,5,2)
check("MACD independent short sequence", near(m$macd_line,c(0,5/6,65/36)))
check("MACD signal independent recurrence", near(m$signal_line,c(0,5/9,25/18)))
check("MACD histogram identity", near(m$histogram,m$macd_line-m$signal_line))
check("MACD invalid ordering", fails(macd(x,5,3,2)))
check("Population SD known answer", near(stdev(c(2,4,4,4,5,5,7,9)),2))
check("SD singleton and constant", stdev(8)==0 && stdev(rep(4,5))==0)
check("SD rejects invalid input", fails(stdev(numeric())) && fails(stdev(c(1,Inf))))
l <- linreg(2+3*(1:10),5,0)
check("Regression exact slope and local intercept", near(l$slope,3) && near(l$intercept,14))
check("Regression pseudocode window length", length(l$predicted_values)==6L)
check("Regression fitted values", near(l$predicted_values, 2+3*(5:10)))
l2 <- linreg(2+3*(1:10),5,1)
check("Regression offset boundaries", near(l2$predicted_values,2+3*(6:9)))
check("Regression invalid/degenerate windows", fails(linreg(x,10,0)) &&
      fails(linreg(x,5,5)) && fails(linreg(x,5,4)) && fails(linreg(x,5,-1)))
r <- rsi(c(1,2,1,3,2),3)
check("RSI seed and Wilder update", near(r,c(NA,NA,NA,75,600/11)))
check("RSI increasing/decreasing/flat", tail(rsi(1:10,3),1)==100 &&
      tail(rsi(10:1,3),1)==0 && tail(rsi(rep(5,10),3),1)==50)
check("RSI insufficient history", all(is.na(rsi(1:3,3))))
st <- stoch_rsi(c(1,2,1,3,2,4,1,5),2,2,2)
rv <- rsi(c(1,2,1,3,2,4,1,5),2)
norm <- (rv-min(rv,na.rm=TRUE))/(max(rv,na.rm=TRUE)-min(rv,na.rm=TRUE))
check("StochRSI K matches independent adjacent averages",
      near(st$k_line,(head(norm,-1)+tail(norm,-1))/2))
check("StochRSI D and compact lengths", length(st$k_line)==7 &&
      length(st$d_line)==6 &&
      near(st$d_line,(head(st$k_line,-1)+tail(st$k_line,-1))/2))
check("StochRSI flat range defined as unavailable", all(is.na(stoch_rsi(rep(3,10),2,2,2)$d_line)))
check("StochRSI insufficient RSI sample", all(is.na(stoch_rsi(1:10,14,3,3)$d_line)))
check("StochRSI invalid smoothing", fails(stoch_rsi(1:10,3,11,2)))
a <- c(1,2,3,2,1,2,3); b <- rep(2,7)
check("Crossover equality and both directions",
      identical(crossover(a,b),c("None","None","Up","None","Down","None","Up")))
check("Crossunder equality and type",
      identical(crossunder(a,b),c("None","False","False","False","True","False","False")))
check("Cross functions short and missing inputs", length(crossover(numeric(),numeric()))==0 &&
      identical(crossunder(1,2),"None") && identical(crossover(c(NA,2),c(1,1)),c("None","None")))
check("Cross functions reject unequal lengths", fails(crossover(1:2,1)) && fails(crossunder(1,1:2)))
s <- load_stocks()
check("Three archival OHLCV frames", length(s)==3 && all(sapply(s,nrow)==252L))
check("Inclusive Q4 date filter", all(sapply(load_stocks(from="2015-10-01"),nrow)==64L))
for (symbol in names(s)) {
  d <- add_indicators(s[[symbol]])
  check(paste(symbol,"date alignment and SMA"), nrow(d)==252L &&
        sum(is.na(d$SMA20))==19L && near(tail(d$SMA20,1),sum(tail(d$Close,20))/20))
  check(paste(symbol,"RSI/Stoch bounds"), all(d$RSI14[!is.na(d$RSI14)]>=0 &
        d$RSI14[!is.na(d$RSI14)]<=100) &&
        all(d$StochD[!is.na(d$StochD)]>=0 & d$StochD[!is.na(d$StochD)]<=1))
  weekly <- aggregate_bars(s[[symbol]],"weekly")
  monthly <- aggregate_bars(s[[symbol]],"monthly")
  check(paste(symbol,"weekly/monthly aggregation"), nrow(weekly)==53L &&
        nrow(monthly)==12L && sum(weekly$Volume)==sum(d$Volume) &&
        sum(monthly$Volume)==sum(d$Volume) && monthly$Open[1]==d$Open[1])
  check(paste(symbol,"next-session execution and causal decisions"),
        identical(d$NextOpenAction,c("HOLD",head(d$Decision,-1))) &&
        identical(head(d$Decision,100),add_indicators(head(s[[symbol]],100))$Decision))
}
cat(sprintf("ALL %d CHECKS PASSED\n",count))
