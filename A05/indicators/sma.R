# Compact output: element j belongs to input row j + period - 1.
sma <- function(data, period) {
  check_data(data, allow_na = TRUE)
  check_period(period)
  if (length(data) < period) stop("Data length must be >= period")
  sma_values <- numeric(length(data) - period + 1L)
  for (i in seq_along(sma_values))
    sma_values[i] <- sum(data[i:(i + period - 1L)]) / period
  return(sma_values)
}
