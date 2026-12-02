# Wilder RSI: seed once, then smooth only new changes.
rsi <- function(data, period) {
  check_data(data)
  check_period(period)
  n <- length(data)
  rsi_values <- rep(NA_real_, n)
  if (n <= period) return(rsi_values)
  diff_values <- diff(data)
  gains <- pmax(diff_values, 0)
  losses <- pmax(-diff_values, 0)
  avg_gain <- sum(gains[seq_len(period)]) / period
  avg_loss <- sum(losses[seq_len(period)]) / period
  value <- function(gain, loss) {
    if (gain == 0 && loss == 0) return(50)
    if (loss == 0) return(100)
    if (gain == 0) return(0)
    100 - 100 / (1 + gain / loss)
  }
  rsi_values[period + 1L] <- value(avg_gain, avg_loss)
  if (n > period + 1L) for (i in (period + 2L):n) {
    avg_gain <- (avg_gain * (period - 1L) + gains[i - 1L]) / period
    avg_loss <- (avg_loss * (period - 1L) + losses[i - 1L]) / period
    rsi_values[i] <- value(avg_gain, avg_loss)
  }
  return(rsi_values)
}
