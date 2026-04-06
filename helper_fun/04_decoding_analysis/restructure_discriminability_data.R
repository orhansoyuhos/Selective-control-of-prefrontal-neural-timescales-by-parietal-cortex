#' Restructure Data for Multi-Class Discriminability Analysis (CORRECTED)
#'
#' This version fixes the "subscript out of bounds" error by correctly
#' implementing a "pseudo-trial" method, mirroring the logic of the working
#' Python script. It constructs temporally-aligned population vectors by
#' sampling trials from each neuron for a given location, ensuring data integrity.
#'
#' @param spike_counts_list A list of spike count matrices (trials x time).
#' @param locations_list A list of corresponding trial location vectors.
#' @param time_periods (Optional) A string defining time periods to average over.
#' @param num_components (Optional) The number of principal components to keep.
#' @param perform_pca A logical indicating whether to perform PCA.
#' @param seed_n A random seed for reproducibility.
#' @return A list containing the processed data array (`data`) and the
#'   corresponding trial labels (`labels`).

restructure_discriminability_data <- function(spike_counts_list, locations_list,
                                              time_periods = NULL,
                                              num_components = NULL,
                                              perform_pca = FALSE,
                                              seed_n = NULL) {
  
  if (!is.null(seed_n)) {
    set.seed(seed_n)
  }
  
  # Step 1: Correctly determine the minimum number of trials for any location,
  # across ALL neurons in the provided list.
  min_trials_per_loc <- min(sapply(locations_list, function(locs) min(table(locs))))
  
  # Step 2: Build the dataset using the "pseudo-trial" method.
  unique_locs <- unique(locations_list[[1]])
  num_neurons <- length(spike_counts_list)
  num_time_points <- ncol(spike_counts_list[[1]])
  
  # Initialize lists to hold the constructed pseudo-trials and their labels
  all_pseudo_trials <- list()
  final_labels_list <- list()
  
  for (loc in unique_locs) {
    for (i in 1:min_trials_per_loc) {
      # For each pseudo-trial, collect one real trial from each neuron for the current location
      current_pseudo_trial <- matrix(NA, nrow = num_neurons, ncol = num_time_points)
      
      for (neuron_j in 1:num_neurons) {
        # Find all trials for this neuron at the current location
        indices_for_loc <- which(locations_list[[neuron_j]] == loc)
        # Randomly sample one of those trials
        chosen_trial_index <- sample(indices_for_loc, 1)
        # Add that trial's data to our pseudo-trial matrix
        current_pseudo_trial[neuron_j, ] <- spike_counts_list[[neuron_j]][chosen_trial_index, ]
      }
      all_pseudo_trials <- append(all_pseudo_trials, list(current_pseudo_trial))
      final_labels_list <- append(final_labels_list, loc)
    }
  }
  
  # Step 3: Combine the list of pseudo-trial matrices into a single 3D array
  # The final dimensions should be (neuron x time x trial)
  num_trials <- length(all_pseudo_trials)
  restructured_data <- array(unlist(all_pseudo_trials), dim = c(num_neurons, num_time_points, num_trials))
  
  # Step 4: Create the final shuffled labels vector
  # We shuffle at the end to ensure trials and labels are shuffled together
  shuffle_order <- sample(1:num_trials)
  restructured_data <- restructured_data[, , shuffle_order]
  final_labels <- factor(unlist(final_labels_list)[shuffle_order])
  
  
  # --- The rest of the function proceeds as before ---
  
  if (!is.null(time_periods)) {
    # This assumes 'calculate_averages' and 'parse_periods' functions are available
    periods <- parse_periods(time_periods)
    restructured_data <- calculate_averages(restructured_data, periods)
  }
  
  num_time_points <- dim(restructured_data)[2]
  
  if (perform_pca) {
    # --- START: CORRECTED PCA DATA FLATTENING ---
    # Permute to (time x trial x neuron)
    permuted_data <- aperm(restructured_data, c(2, 3, 1))
    # Reshape to ( (time*trial) x neuron ) so neurons are the columns (features) for PCA
    flattened_data <- matrix(permuted_data, ncol = num_neurons)
    # --- END: CORRECTED PCA DATA FLATTENING ---
    
    variances <- apply(flattened_data, 2, var)
    non_constant_cols <- variances > 1e-10
    
    if (sum(non_constant_cols) < num_components) {
      stop(paste("Not enough non-constant neurons for PCA. Need", num_components,
                 "but found only", sum(non_constant_cols)))
    }
    pca_results <- prcomp(flattened_data[, non_constant_cols], scale. = TRUE)
    top_components_flat <- t(pca_results$x[, 1:num_components])
    
    final_data <- array(top_components_flat, dim = c(num_components, num_time_points, num_trials))
    final_data <- aperm(final_data, c(2, 1, 3)) # Permute to time x components x trial
    
  } else {
    # Permute to time x neuron x trial
    final_data <- aperm(restructured_data, c(2, 1, 3))
  }
  
  return(list("data" = final_data, "labels" = final_labels))
}

