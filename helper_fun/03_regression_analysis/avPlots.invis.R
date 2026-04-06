#' Invisibly Generate Added-Variable Plots
#'
#' A wrapper for `car::avPlots` that captures the plot data without rendering
#' the plot to the screen. This is useful for custom plotting with ggplot2.
#'
#' @param MODEL A model object (e.g., from `lm` or `rlm`).
#' @param ... Additional arguments passed to `car::avPlots`.
#' @return A list of matrices containing the data for the added-variable plots.

avPlots.invis <- function(MODEL, ...) {
  ff <- tempfile()
  png(filename = ff)
  OUT <- car::avPlots(MODEL, ...)
  dev.off()
  unlink(ff)
  OUT
}