#' Generate a Chance Level CI Curve for Multi-Class Decoding (REVISED)
#'
#' Simulates the trial selection process for a multi-class problem to generate
#' a 95% confidence interval for chance-level performance, now with a controllable
#' step size for neuron counts.
#'
#' @param locations_list The complete list of trial location vectors.
#' @param group_indices The indices of all neurons in the group being analyzed.
#' @param num_locations The number of unique classes (locations) being decoded.
#' @param k_fold The number of folds used in the original cross-validation.
#' @param max_neurons The maximum number of neurons on the x-axis of the curve.
#' @param min_neurons The minimum number of neurons on the x-axis.
#' @param step_size The increment to use when stepping through neuron counts.
#' @param n_simulations The number of simulations to run at each neuron count.
#' @param seed_n A random seed for reproducibility.
#' @return A data frame with `n_neurons`, `lower_ci`, and `upper_ci`.

generate_multiclass_chance_ci <- function(locations_list, group_indices, num_locations,
                                          k_fold, max_neurons, min_neurons,
                                          step_size = 2,
                                          n_simulations = 1000, seed_n = 123) {
  
  set.seed(seed_n)
  
  # Define the sequence of neuron counts to test
  neuron_steps <- seq(from = min_neurons, to = max_neurons, by = step_size)
  
  results_list <- list() # Store results in a list
  
  chance_prob <- 1 / num_locations
  
  for (n_neurons in neuron_steps) {
    
    simulated_test_trials <- numeric(n_simulations)
    
    for (i in 1:n_simulations) {
      # Ensure there are enough neurons to sample from
      if (length(group_indices) < n_neurons) {
        warning(paste("Cannot sample", n_neurons, "neurons, only", length(group_indices), "available. Skipping."))
        next
      }
      sampled_indices <- sample(group_indices, n_neurons)
      
      min_trials_per_loc <- min(sapply(locations_list[sampled_indices], function(locs) {
        min(table(locs))
      }))
      
      total_trials_for_decoding <- num_locations * min_trials_per_loc
      simulated_test_trials[i] <- total_trials_for_decoding / k_fold
    }
    
    avg_n_test_trials <- round(mean(simulated_test_trials, na.rm = TRUE))
    
    if (is.nan(avg_n_test_trials) || avg_n_test_trials == 0) next
    
    # Use the correct chance probability
    lower_bound <- qbinom(p = 0.025, size = avg_n_test_trials, prob = chance_prob)
    upper_bound <- qbinom(p = 0.975, size = avg_n_test_trials, prob = chance_prob)
    
    # Append results for the current step to the list
    results_list[[as.character(n_neurons)]] <- data.frame(
      n_neurons = n_neurons,
      lower_ci = lower_bound / avg_n_test_trials,
      upper_ci = upper_bound / avg_n_test_trials
    )
  }
  
  # Combine all results from the list into a single data frame
  final_results_df <- do.call(rbind, results_list)
  row.names(final_results_df) <- NULL # Clean up row names
  
  return(final_results_df)
}
