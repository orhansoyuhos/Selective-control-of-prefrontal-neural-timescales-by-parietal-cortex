#' Print Summary Statistics for a Vector
#'
#' A utility function to calculate and print key summary statistics for a numeric vector.
#'
#' @param data_vector A numeric vector.
#' @param group_name A character string to identify the data in the printed output.
#' @return This function does not return a value; it prints the summary to the console.

print_stats <- function(data_vector, group_name) {
  n_val <- length(data_vector)
  mean_val <- mean(data_vector)
  sd_val <- sd(data_vector)
  median_val <- median(data_vector)
  iqr_val <- IQR(data_vector)
  min_val <- min(data_vector)
  max_val <- max(data_vector)
  
  cat(sprintf("%s Tau Neurons: (N = %d, Mean = %.2f, SD = %.2f, Median = %.2f, IQR = %.2f, Min = %.2f, Max = %.2f)\n",
              group_name, n_val, mean_val, sd_val, median_val, iqr_val, min_val, max_val))
}