#' Calculate Average Activity over Time Periods
#'
#' Calculates the mean neuronal activity over specified time periods (e.g., transient
#' and sustained) for each neuron and trial.
#'
#' @param data A 3D array of spike data (neurons x time points x trials).
#' @param periods A list containing two numeric vectors, 'transient' and 'sustained',
#'   each specifying the start and end bin indices for the respective period.
#' @return A 3D array containing the averaged activity (neurons x periods x trials).

calculate_averages <- function(data, periods) {
  
  averages <- array(dim = c(dim(data)[1], 2, dim(data)[3]))
  
  # Transient period average
  averages[, 1, ] <- apply(data[, periods$transient[1]:periods$transient[2], ], c(1, 3), mean, na.rm = TRUE)
  
  # Sustained period average
  averages[, 2, ] <- apply(data[, periods$sustained[1]:periods$sustained[2], ], c(1, 3), mean, na.rm = TRUE)
  
  return(averages)
}