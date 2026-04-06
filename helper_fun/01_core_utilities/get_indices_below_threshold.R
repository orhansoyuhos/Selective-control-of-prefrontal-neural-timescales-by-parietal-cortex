#' Get Neuron Indices Below a Trial Count Threshold
#'
#' Identifies neurons that have fewer than a specified number of trials.
#'
#' @param trials_data A list where each element is a data frame or matrix of trials for one neuron.
#' @param threshold The minimum number of trials required.
#' @return A numeric vector of indices for neurons that are below the threshold.

get_indices_below_threshold <- function(trials_data, threshold) {
  neuron_indices_below_threshold <- numeric()
  
  for (n in seq_along(trials_data)) {
    if (nrow(trials_data[[n]]) < threshold) {
      neuron_indices_below_threshold <- c(neuron_indices_below_threshold, n)
    }
  }
  
  return(neuron_indices_below_threshold)
}