#' Single Exponential Decay Function
#'
#' A mathematical function defining a single exponential decay curve with an offset.
#' Used for fitting autocorrelation functions.
#'
#' @param x The independent variable (e.g., time lag).
#' @param a Amplitude parameter.
#' @param tau The decay constant (timescale).
#' @param b The vertical offset parameter.
#' @return The calculated value of the exponential decay function.

single_exp <- function(x, a, tau, b) {
  return(a * (exp(-x / tau) + b))
}