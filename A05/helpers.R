# Shared validation uses base R only.
check_data <- function(data, allow_na = FALSE) {
  if (!is.numeric(data) || !is.null(dim(data)) || !length(data))
    stop("data must be a nonempty numeric vector")
  bad <- if (allow_na) is.infinite(data) | is.nan(data) else !is.finite(data)
  if (any(bad)) stop("data contains unsupported missing/nonfinite values")
}
check_period <- function(period, label = "period") {
  if (!is.numeric(period) || length(period) != 1L ||
      !is.finite(period) || period < 1 || period != floor(period))
    stop(paste(label, "must be a positive integer"))
}
