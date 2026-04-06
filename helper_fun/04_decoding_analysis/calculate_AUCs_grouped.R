#' Calculate Normalized Area Under Curve (AUC) for Grouped Iterations
#'
#' Averages decoding accuracy curves, calculates the area between the curve and
#' the chance CI's upper bound, and normalizes this value by the maximum
#' possible area (between 100% accuracy and the CI bound).
#'
#' @param data A list containing the decoding results, including the CI.
#' @param stimuli_type The stimulus type ("single" or "popout").
#' @param period The analysis period ("transient" or "sustained").
#' @param group The neuron group ("short" for short-tau, "long" for long-tau).
#' @param grouped_n The number of random groups to create.
#' @param seed_n The random seed_n for reproducibility.
#' @return A list containing a vector of normalized AUC values (`auc_values`) and
#'   a list of the averaged data curves (`averaged_data`).

calculate_AUCs_grouped <- function(data, stimuli_type, period, group,
                                   grouped_n = 100, 
                                   seed_n) {
  
  data_full <- data[[group]]$processed[[period]]
  baseline_curve <- data[[group]]$ci$upper_ci
  # Create the data_matrix for averaging by EXCLUDING the first column
  data_matrix <- data_full[, -1]
  
  if (nrow(data_matrix) != length(baseline_curve)) {
    stop("The number of neuron steps in the data matrix and CI curve do not match.")
  }
  
  # Calculate the normalization factor: the max possible AUC above the CI curve
  perfect_curve <- rep(1.0, length(baseline_curve))
  max_possible_adjusted <- perfect_curve - baseline_curve
  max_possible_adjusted[max_possible_adjusted < 0] <- 0
  norm_auc <- sum(diff(1:length(max_possible_adjusted)) * (head(max_possible_adjusted, -1) + tail(max_possible_adjusted, -1)) / 2)
  
  n_iterations <- ncol(data_matrix)
  auc_values <- numeric(grouped_n)
  averaged_data_list <- vector("list", grouped_n)
  
  set.seed(seed_n)
  shuffled_indices <- sample(n_iterations)
  iteration_groups <- split(shuffled_indices, cut(seq_along(shuffled_indices), grouped_n, labels = FALSE))
  
  for (i in seq_along(iteration_groups)) {
    group_indices <- iteration_groups[[i]]
    averaged_data <- rowMeans(data_matrix[, group_indices, drop = FALSE], na.rm = TRUE)
    
    adjusted_data <- averaged_data - baseline_curve
    adjusted_data[adjusted_data < 0] <- 0
    
    averaged_data_list[[i]] <- adjusted_data
    
    # Calculate the raw AUC for this iteration
    auc <- sum(diff(1:length(adjusted_data)) * (head(adjusted_data, -1) + tail(adjusted_data, -1)) / 2)

    # Normalize the AUC, handling the case of division by zero
    if (norm_auc > 0) {
      auc_values[i] <- auc / norm_auc
    } else {
      auc_values[i] <- 0
    }
    
  }
  
  return(list(auc_values = auc_values, averaged_data = averaged_data_list))
}