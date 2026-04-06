#' Process and Reshape Raw Multi-Class Decoding Results
#'
#' Takes the raw, named-list output from the stepped decoding analysis and
#' correctly reshapes it into two data frames (transient and sustained).
#'
#' @param group_data The raw named list of decoding results.
#' @param max_number The maximum number of neurons to include in the output.
#' @param min_number The starting number of neurons to include.
#' @return A list containing the reshaped `transient` and `sustained` data frames.

process_multiclass_decoding_results <- function(group_data, max_number = 120, min_number = 3) {
  
  neuron_counts <- as.numeric(names(group_data))
  indices_to_keep <- which(neuron_counts >= min_number & neuron_counts <= max_number)
  group_data_filtered <- group_data[indices_to_keep]
  neuron_counts_filtered <- neuron_counts[indices_to_keep]

  # sapply will create a matrix where columns are neuron steps and rows are resamples.
  transient_matrix <- sapply(group_data_filtered, function(x) x[, 1])
  sustained_matrix <- sapply(group_data_filtered, function(x) x[, 2])
  
  # Transpose the matrices so rows are neuron steps and columns are resamples.
  transient_df <- as.data.frame(t(transient_matrix))
  sustained_df <- as.data.frame(t(sustained_matrix))

  # Add the n_neurons column
  transient_df$n_neurons <- neuron_counts_filtered
  sustained_df$n_neurons <- neuron_counts_filtered
  
  # Reorder to make 'n_neurons' the first column
  transient_df <- transient_df[, c("n_neurons", setdiff(names(transient_df), "n_neurons"))]
  sustained_df <- sustained_df[, c("n_neurons", setdiff(names(sustained_df), "n_neurons"))]
  
  return(list(transient = transient_df, sustained = sustained_df))
}