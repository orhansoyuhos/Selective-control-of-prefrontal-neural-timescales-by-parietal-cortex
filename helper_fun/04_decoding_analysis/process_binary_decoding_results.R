#' Process and Reshape Raw Decoding Results
#'
#' Takes the raw, nested list output from the decoding analysis and reshapes it
#' into two data frames (transient and sustained).
#'
#' @param group_data The raw nested list of decoding results.
#' @param max_number The maximum number of neurons (rows) to include.
#' @param min_number The starting number of neurons (e.g., num_components from PCA).
#' @return A list containing the reshaped `transient` and `sustained` data frames.

process_binary_decoding_results <- function(group_data, max_number = 118, min_number = 3) {
  
  extract_and_reshape_data <- function(data, index) {
    do.call(cbind, lapply(data, function(x) x[, index]))
  }
  
  transient_matrix <- extract_and_reshape_data(group_data, 1)
  sustained_matrix <- extract_and_reshape_data(group_data, 2)
  
  # Transpose and convert to data frames
  transient_df <- as.data.frame(t(transient_matrix[, 1:max_number]))
  sustained_df <- as.data.frame(t(sustained_matrix[, 1:max_number]))
  
  # Create the explicit 'n_neurons' column
  # This maps the first row to min_number, the second to min_number + 1, etc.
  neuron_counts <- seq.int(from = min_number, to = min_number + max_number - 1)
  
  transient_df$n_neurons <- neuron_counts
  sustained_df$n_neurons <- neuron_counts
  
  # Reorder to make 'n_neurons' the first column
  transient_df <- transient_df[, c("n_neurons", setdiff(names(transient_df), "n_neurons"))]
  sustained_df <- sustained_df[, c("n_neurons", setdiff(names(sustained_df), "n_neurons"))]
  
  return(list(transient = transient_df, sustained = sustained_df))
}
