#' Perform Multi-Class Neuron-Dropping Decoding
#'
#' Iteratively calculates multi-class decoding accuracy by systematically
#' varying the number of neurons included in the analysis, with a controllable
#' step size.
#'
#' @param spike_counts_list A list of spike count matrices for all neurons.
#' @param locations_list A list of corresponding trial location vectors.
#' @param group_indices The indices of neurons for the analysis.
#' @param k_fold Number of folds for cross-validation.
#' @param resampling_k Number of random subsamples for each neuron count.
#' @param perform_pca Logical, whether to perform PCA.
#' @param num_components Number of principal components.
#' @param time_periods String defining the time periods for analysis.
#' @param step_size The increment to use when increasing the number of neurons.
#' @param seed_n A random seed for reproducibility.
#' @return A list containing the decoding accuracies for each neuron count step.

perform_multiclass_neuron_dropping <- function(spike_counts_list, locations_list, group_indices,
                                               k_fold, resampling_k,
                                               perform_pca, num_components,
                                               time_periods, step_size = 1,
                                               seed_n = 123) {
  
  # This inner function runs one full iteration for a random sample of neurons
  run_single_decoding_iter <- function(j, s = seed_n) {
    set.seed(s + j)
    
    sampled_indices <- sample(group_indices, n_neurons)
    
    # Restructure the data for the sampled subset of neurons
    restructured_sample <- restructure_discriminability_data(
      spike_counts_list = spike_counts_list[sampled_indices],
      locations_list = locations_list[sampled_indices],
      time_periods = time_periods,
      perform_pca = perform_pca,
      num_components = num_components,
      seed_n = s + j
    )
    
    # Compute the decoding accuracy for the restructured data
    accuracies <- compute_decoding_accuracy(
      restructured_data = restructured_sample$data,
      analysis_type = "discriminability",
      labels = restructured_sample$labels,
      calculate_distance = FALSE,
      k_fold = k_fold,
      seed_n = s
    )
    
    return(accuracies)
  }
  
  total_neurons <- length(group_indices)
  all_accuracies <- list() 
  
  # Create the sequence of neuron counts based on the step size
  neuron_steps <- seq(from = num_components, to = total_neurons, by = step_size)
  
  # Ensure the full population is always included as the final step
  if (tail(neuron_steps, 1) != total_neurons) {
    neuron_steps <- c(neuron_steps, total_neurons)
  }
  
  # Loop over the specified sequence of neuron counts
  for (n_neurons in neuron_steps) {
    resampling_results <- pbapply::pblapply(1:resampling_k, run_single_decoding_iter)
    accuracies_matrix <- do.call(rbind, resampling_results)
    all_accuracies[[as.character(n_neurons)]] <- accuracies_matrix
  }
  
  return(list(accuracies = all_accuracies))
}