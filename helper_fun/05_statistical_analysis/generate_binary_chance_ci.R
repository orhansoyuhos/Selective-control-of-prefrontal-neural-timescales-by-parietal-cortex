#' Generate a Chance Level Confidence Interval Curve Post-Hoc
#'
#' Simulates the trial selection process to generate a curve representing the
#' two-sided 95% confidence interval (lower and upper bounds) of the chance level.
#'
#' @param group_indices The indices of all neurons in the group being analyzed.
#' @param in_trials The complete list of trial matrices for the 'in-RF' condition.
#' @param out_trials The complete list of trial matrices for the 'out-RF' condition.
#' @param k_fold The number of folds used in the original cross-validation.
#' @param max_neurons The maximum number of neurons on the x-axis of the curve.
#' @param min_neurons The minimum number of neurons on the x-axis (e.g., num_components).
#' @param n_simulations The number of simulations to run at each neuron count.
#' @param seed_n A random seed for reproducibility.
#' @return A data frame with columns for `n_neurons`, `lower_ci`, and `upper_ci`.

generate_binary_chance_ci <- function(group_indices, in_trials, out_trials,
                                      k_fold, max_neurons, min_neurons,
                                      n_simulations = 1000, seed_n = 123) {
  
  # Set the seed for reproducible random sampling
  set.seed(seed_n)
  
  # This data frame will store the final results
  results_df <- data.frame(
    n_neurons = min_neurons:max_neurons,
    lower_ci = numeric(max_neurons - min_neurons + 1),
    upper_ci = numeric(max_neurons - min_neurons + 1)
  )
  
  # Loop through each point on the neuron-dropping curve
  for (n_neurons in min_neurons:max_neurons) {
    
    simulated_test_trials <- numeric(n_simulations)
    
    for (i in 1:n_simulations) {
      sampled_indices <- sample(group_indices, n_neurons)
      min_trials_in <- min(sapply(in_trials[sampled_indices], nrow))
      min_trials_out <- min(sapply(out_trials[sampled_indices], nrow))
      trials_to_sample <- min(min_trials_in, min_trials_out)
      total_trials_for_decoding <- 2 * trials_to_sample
      simulated_test_trials[i] <- total_trials_for_decoding / k_fold
    }
    
    avg_n_test_trials <- round(mean(simulated_test_trials))
    
    # Calculate the 2.5th percentile for the lower bound
    chance_counts_lower_bound <- qbinom(p = 0.025, size = avg_n_test_trials, prob = 0.5)
    
    # Calculate the 97.5th percentile for the upper bound
    chance_counts_upper_bound <- qbinom(p = 0.975, size = avg_n_test_trials, prob = 0.5)
    
    # Convert counts to proportions (accuracies)
    lower_ci <- chance_counts_lower_bound / avg_n_test_trials
    upper_ci <- chance_counts_upper_bound / avg_n_test_trials
    
    # Store the final CI values for this neuron count
    results_df[n_neurons - min_neurons + 1, "lower_ci"] <- lower_ci
    results_df[n_neurons - min_neurons + 1, "upper_ci"] <- upper_ci
  }
  
  return(results_df)
}