# Retain the exact window boundaries given in the brief.
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  check_data(regressionSource)
  check_period(regressionLength, "regressionLength")
  if (length(regressionOffset) != 1L || !is.numeric(regressionOffset) ||
      !is.finite(regressionOffset) || regressionOffset < 0 ||
      regressionOffset != floor(regressionOffset))
    stop("regressionOffset must be a nonnegative integer")
  n <- length(regressionSource)
  if (regressionLength > n) stop("regressionLength exceeds data length")
  if (regressionOffset >= regressionLength)
    stop("regressionOffset must be less than regressionLength")
  start_index <- max(1, n - regressionLength + regressionOffset)
  end_index <- min(n, n - regressionOffset)
  if (end_index - start_index + 1L < 2L)
    stop("Regression window must contain at least two observations")
  source_subset <- regressionSource[start_index:end_index]
  index_values <- seq_along(source_subset)
  mean_index <- sum(index_values) / length(index_values)
  mean_source <- sum(source_subset) / length(source_subset)
  numerator <- sum((index_values - mean_index) *
                   (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)
  slope <- numerator / denominator
  intercept <- mean_source - slope * mean_index
  predicted_values <- slope * index_values + intercept
  result <- list(slope = slope, intercept = intercept,
                 predicted_values = predicted_values)
  return(result)
}
