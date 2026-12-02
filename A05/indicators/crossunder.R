# Character output follows the pseudocode: None / True / False.
crossunder <- function(arr1, arr2) {
  if (length(arr1) != length(arr2)) stop("Both arrays must have same length")
  if (!is.numeric(arr1) || !is.numeric(arr2)) stop("Arrays must be numeric")
  crossunder_signals <- rep("False", length(arr1))
  if (length(arr1)) crossunder_signals[1] <- "None"
  if (length(arr1) > 1L) for (i in 2:length(arr1)) {
    if (!all(is.finite(c(arr1[i-1L], arr1[i], arr2[i-1L], arr2[i])))) next
    if (arr1[i] < arr2[i] && arr1[i-1L] >= arr2[i-1L])
      crossunder_signals[i] <- "True"
  }
  return(crossunder_signals)
}
