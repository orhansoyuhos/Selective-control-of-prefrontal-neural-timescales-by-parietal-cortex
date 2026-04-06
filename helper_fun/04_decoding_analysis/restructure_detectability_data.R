#' Restructure and Preprocess Trial Data for Decoding
#'
#' A key preprocessing function that takes trial-by-trial spike data, samples an
#' equal number of trials per condition, restructures the data into a 3D array,
#' optionally averages over time periods, and optionally performs PCA.
#'
#' @param trials_spike_in A list of trial matrices for the 'in-RF' condition.
#' @param trials_spike_out A list of trial matrices for the 'out-RF' condition.
#' @param time_periods (Optional) A string defining time periods to average over.
#' @param num_samples (Optional) The number of trials to sample. If NULL, the
#'   minimum across all neurons is used.
#' @param num_components (Optional) The number of principal components to keep.
#' @param perform_pca A logical indicating whether to perform PCA.
#' @param return_random A logical for debugging; if TRUE, returns random data with the same dimensions.
#' @param seed_n A random seed for reproducibility.
#' @return A list containing the final processed data array (`data`) and the
#'   number of trials sampled (`num_samples`).

restructure_detectability_data <- function(trials_spike_in, trials_spike_out,
                                           time_periods = NULL,
                                           num_samples = NULL, num_components = NULL,
                                           perform_pca = FALSE, return_random = FALSE,
                                           seed_n = NULL) {
  
  set.seed(seed_n)
  
  min_trials_in <- min(sapply(trials_spike_in, nrow))
  min_trials_out <- min(sapply(trials_spike_out, nrow))
  trials_to_sample <- if (is.null(num_samples)) {
    min(min_trials_in, min_trials_out)
  } else {
    num_samples
  }
  
  sampled_combined_data <- Map(sample_min_trials, trials_spike_in, trials_spike_out, trials_to_sample)
  
  num_neurons <- length(sampled_combined_data)
  num_time_points <- ncol(sampled_combined_data[[1]])
  num_trials <- nrow(sampled_combined_data[[1]])
  
  restructured_data <- array(dim = c(num_neurons, num_time_points, num_trials))
  
  for (neuron in 1:num_neurons) {
    for (trial in 1:num_trials) {
      restructured_data[neuron, , trial] <- sampled_combined_data[[neuron]][trial, ]
    }
  }
  
  if (!is.null(time_periods)) {
    periods <- parse_periods(time_periods)
    restructured_data <- calculate_averages(restructured_data, periods)
  }
  
  num_time_points <- dim(restructured_data)[2]
  
  if (perform_pca) {
    flattened_data <- matrix(nrow = num_neurons, ncol = num_time_points * trials_to_sample * 2)
    
    for (neuron in 1:num_neurons) {
      neuron_data <- restructured_data[neuron, , ]
      flattened_data[neuron, ] <- as.vector(t(neuron_data))
    }
    
    transposed_flattened_data <- t(flattened_data)
    pca_results <- prcomp(transposed_flattened_data, scale. = TRUE)
    top_components <- pca_results$x[, 1:num_components]
    
    reshaped_top_components <- array(dim = c(num_time_points, num_components, trials_to_sample*2))
    for (component in 1:num_components) {
      reshaped_top_components[, component, ] <- matrix(top_components[, component],
                                                       nrow = num_time_points,
                                                       ncol = trials_to_sample*2,
                                                       byrow = TRUE)
    }
    final_data <- reshaped_top_components
  } else {
    final_data <- aperm(restructured_data, c(2, 1, 3))
  }
  
  if (return_random) {
    random_data <- array(runif(length(final_data)), dim = dim(final_data))
    return(list("data" = random_data, "num_samples" = trials_to_sample))
  } else {
    return(list("data" = final_data, "num_samples" = trials_to_sample))
  }
}