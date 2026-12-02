# Seed with the first price, as specified in the assignment.
ema <- function(data, period) {
  check_data(data)
  check_period(period)
  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))
  ema_values[1] <- data[1]
  if (length(data) > 1L) for (i in 2:length(data))
    ema_values[i] <- (data[i] - ema_values[i - 1L]) *
      multiplier + ema_values[i - 1L]
  return(ema_values)
}
