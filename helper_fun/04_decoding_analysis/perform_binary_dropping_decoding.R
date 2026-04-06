#' Perform Neuron-Dropping Decoding Analysis
#'
#' Iteratively calculates decoding accuracy by systematically varying the number
#' of neurons. This version integrates the data restructuring and decoding steps
#' directly into the resampling loop.
#'
#' @param in_trials A list of trial matrices for the 'in-RF' condition.
#' @param out_trials A list of trial matrices for the 'out-RF' condition.
#' @param group_indices The indices of neurons for the analysis.
#' @param k_fold Number of folds for cross-validation.
#' @param resampling_k Number of random subsamples for each neuron count.
#' @param perform_pca Logical, whether to perform PCA.
#' @param num_components Number of principal components.
#' @param time_periods String defining the time periods for analysis.
#' @param seed_n A random seed for reproducibility.
#' @return A list containing accuracies and distances for each neuron count.
perform_binary_dropping_decoding <- function(in_trials, out_trials, group_indices,
                                             k_fold, resampling_k,
                                             perform_pca, num_components,
                                             time_periods, seed_n = 123) {
  
  # This inner function runs the decoding for one random sample of neurons
  run_single_decoding_iter <- function(j, s = seed_n) {
    set.seed(s + j)
    
    # Sample n_neurons from the provided group
    sampled_indices <- sample(group_indices, n_neurons)
    
    # Restructure data for the sampled neurons
    restructured_sample <- restructure_detectability_data(
      trials_spike_in = in_trials[sampled_indices],
      trials_spike_out = out_trials[sampled_indices],
      time_periods = time_periods,
      perform_pca = perform_pca,
      num_components = num_components,
      seed_n = s + j
    )
    
    # Compute decoding accuracy on the restructured data
    results <- compute_decoding_accuracy(
      restructured_data = restructured_sample$data,
      analysis_type = "detectability",
      k_fold = k_fold,
      seed_n = s
    )
    
    return(results)
  }
  
  total_neurons <- length(group_indices)
  all_accuracies <- vector("list", length = total_neurons - num_components + 1)
  all_distances <- vector("list", length = total_neurons - num_components + 1)
  
  # Loop from num_components to total_neurons
  for (n_neurons in num_components:total_neurons) {
    
    # Run the decoding 'resampling_k' times for the current n_neurons
    # The inner function has access to 'n_neurons' from this parent environment
    resampling_results <- pblapply(1:resampling_k, run_single_decoding_iter)
    
    # Combine results from all resampling iterations
    accuracies <- do.call(rbind, lapply(resampling_results, `[[`, "accuracy"))
    distances <- do.call(rbind, lapply(resampling_results, `[[`, "distances"))
    
    all_accuracies[[n_neurons - num_components + 1]] <- accuracies
    all_distances[[n_neurons - num_components + 1]] <- distances
  }
  
  return(list(accuracies = all_accuracies, distances = all_distances))
}