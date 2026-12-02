# Assignment variant: global RSI range, then SMA K and SMA D.
# This is descriptive and must not be used for historical trade signals.
stoch_rsi <- function(data, period, k_period, d_period) {
  check_data(data)
  for (p in list(period, k_period, d_period)) check_period(p)
  n <- length(data)
  if (k_period > n || d_period > n - k_period + 1L)
    stop("Smoothing periods exceed available output length")
  rsi_values <- rsi(data, period)
  valid <- rsi_values[is.finite(rsi_values)]
  k_values <- rep(NA_real_, n)
  if (length(valid) && max(valid) > min(valid))
    k_values <- (rsi_values - min(valid)) / (max(valid) - min(valid))
  k_line <- sma(k_values, k_period)
  d_line <- sma(k_line, d_period)
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
