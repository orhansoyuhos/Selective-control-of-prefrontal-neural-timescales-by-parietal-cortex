#' Find Bimodality Threshold from Data Density
#'
#' Estimates the kernel density of a data distribution and finds the threshold
#' that separates two modes by identifying the point of minimum density between peaks.
#'
#' @param tau A numeric vector of data (e.g., timescale values).
#' @param condi_str A character string to label the data group in the output data frame.
#' @return A list containing a data frame for plotting (`data_long`) and the
#'   calculated numeric `threshold`.

find_threshold <- function(tau, condi_str) {
  
  data_long <- data.frame(value = tau,
                          group = rep(paste0(condi_str, "\n(n = ", length(tau), ")"),
                                      length(tau)))
  
  dens <- density(tau, kernel = "gaussian", adjust = 1)
  second_deriv <- diff(sign(diff(dens$y)))
  local_minima_indices <- which(second_deriv == 2) + 1
  
  global_minimum_index <- which.min(dens$y[local_minima_indices])
  threshold <- dens$x[local_minima_indices[global_minimum_index]]
  
  return(list(data_long = data_long, threshold = threshold))
}