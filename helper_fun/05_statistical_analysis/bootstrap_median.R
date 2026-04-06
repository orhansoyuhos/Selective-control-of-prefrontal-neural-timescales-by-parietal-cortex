#' Calculate Median for Bootstrapping
#'
#' A helper function designed to be used with the `boot()` function from the
#' 'boot' package to calculate the median of a bootstrapped sample.
#'
#' @param data The data vector for bootstrapping.
#' @param indices The indices of the bootstrap sample.
#' @return The median of the bootstrapped sample.

bootstrap_median <- function(data, indices) {
  median(data[indices])
}