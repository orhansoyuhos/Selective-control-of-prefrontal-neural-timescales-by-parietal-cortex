#' Extract Spike Data for a Single Neuron
#'
#' Retrieves spike counts for a specific neuron across different conditions
#' and converts them to firing rates.
#'
#' @param neuron_id The ID of the neuron to extract data for.
#' @param desired_time_bins A vector of time bins to extract.
#' @param data_type A string indicating the data type (e.g., "spike_count_control_c").
#' @param spike_data The main list object containing all spike data.
#' @param full_time_points A vector of all possible time points in the experiment.
#' @param conversion_factor A factor to convert spike counts to firing rate (e.g., spikes/sec).
#' @return A data frame with firing rates for the specified neuron and time bins.

get_spike_data <- function(neuron_id, desired_time_bins, data_type,
                           spike_data, full_time_points, conversion_factor) {
  
  spikes <- spike_data[[data_type]]
  
  desired_indices <- which(full_time_points %in% desired_time_bins)
  
  data.frame(
    neuron = neuron_id,
    time_bin = desired_time_bins,
    spike_SSC_in = spikes[["spike_SSC_in"]][neuron_id, desired_indices] * conversion_factor,
    spike_SSC_out = spikes[["spike_SSC_out"]][neuron_id, desired_indices] * conversion_factor,
    spike_PSC_in = spikes[["spike_PSC_in"]][neuron_id, desired_indices] * conversion_factor,
    spike_PSC_out = spikes[["spike_PSC_out"]][neuron_id, desired_indices] * conversion_factor
  )
}