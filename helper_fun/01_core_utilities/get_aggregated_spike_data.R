#' Aggregate and Normalize Spike Data
#'
#' Fetches spike data for multiple neurons, calculates mean spike trains,
#' normalizes them based on a baseline period, and computes differences.
#'
#' @param neuron_ids A vector of neuron IDs to process.
#' @param selected_time_points A vector of time points to extract.
#' @param data_type A string indicating the data type (e.g., "spike_count_control_c").
#' @param spike_data The main list object containing all spike data.
#' @param all_time_points A vector of all possible time points in the experiment.
#' @param conversion_factor A factor to convert spike counts to firing rate (e.g., spikes/sec).
#' @param time_start Optional start time for calculating specific range statistics.
#' @param time_end Optional end time for calculating specific range statistics.
#' @return A list containing raw, averaged, normalized, and difference data frames.

get_aggregated_spike_data <- function(neuron_ids, selected_time_points, data_type,
                                      spike_data, all_time_points, conversion_factor,
                                      time_start = NULL, time_end = NULL) {
  
  # Fetch individual neuron spike data using the get_spike_data helper
  neuron_data <- do.call(rbind, lapply(neuron_ids, function(id) {
    get_spike_data(id, selected_time_points, data_type, spike_data, all_time_points, conversion_factor)
  }))
  
  # Calculate mean spike train across trials for each neuron
  u_neuron_data <- neuron_data %>%
    group_by(neuron, time_bin) %>%
    summarize(
      u_spike_SSC_in = mean(spike_SSC_in, na.rm = TRUE),
      u_spike_SSC_out = mean(spike_SSC_out, na.rm = TRUE),
      u_spike_PSC_in = mean(spike_PSC_in, na.rm = TRUE),
      u_spike_PSC_out = mean(spike_PSC_out, na.rm = TRUE),
      .groups = 'drop'
    )
  
  # Calculate per-neuron baseline mean and SD for normalization
  normalized_data <- neuron_data %>%
    group_by(neuron) %>%
    mutate(
      baseline_SSC_in = mean(spike_SSC_in[time_bin >= -300 & time_bin < 0], na.rm = TRUE),
      baseline_SSC_out = mean(spike_SSC_out[time_bin >= -300 & time_bin < 0], na.rm = TRUE),
      baseline_PSC_in = mean(spike_PSC_in[time_bin >= -300 & time_bin < 0], na.rm = TRUE),
      baseline_PSC_out = mean(spike_PSC_out[time_bin >= -300 & time_bin < 0], na.rm = TRUE),
      baseline_all = mean(c(baseline_SSC_in, baseline_SSC_out, baseline_PSC_in, baseline_PSC_out), na.rm = TRUE),
      SD_baseline_all = sd(c(
        spike_SSC_in[time_bin >= -300 & time_bin < 0],
        spike_SSC_out[time_bin >= -300 & time_bin < 0],
        spike_PSC_in[time_bin >= -300 & time_bin < 0],
        spike_PSC_out[time_bin >= -300 & time_bin < 0]
      ), na.rm = TRUE)
    ) %>%
    mutate(
      u_spike_SSC_in = ifelse(SD_baseline_all > 0, (spike_SSC_in - baseline_all) / SD_baseline_all, NA),
      u_spike_SSC_out = ifelse(SD_baseline_all > 0, (spike_SSC_out - baseline_all) / SD_baseline_all, NA),
      u_spike_PSC_in = ifelse(SD_baseline_all > 0, (spike_PSC_in - baseline_all) / SD_baseline_all, NA),
      u_spike_PSC_out = ifelse(SD_baseline_all > 0, (spike_PSC_out - baseline_all) / SD_baseline_all, NA)
    ) %>%
    ungroup()
  
  # Calculate spike differences and aggregate by time bin
  diff_data <- normalized_data %>%
    mutate(
      spike_diff_SSC = u_spike_SSC_in - u_spike_SSC_out,
      spike_diff_PSC = u_spike_PSC_in - u_spike_PSC_out
    ) %>%
    group_by(time_bin) %>%
    summarize(
      u_spike_diff_SSC = mean(spike_diff_SSC, na.rm = TRUE),
      u_spike_diff_PSC = mean(spike_diff_PSC, na.rm = TRUE),
      SE_spike_diff_SSC = sd(spike_diff_SSC, na.rm = TRUE) / sqrt(n()),
      SE_spike_diff_PSC = sd(spike_diff_PSC, na.rm = TRUE) / sqrt(n()),
      .groups = 'drop'
    )
  
  # Calculate mean normalized differences for a specific time range if provided
  specific_range <- NULL
  if (!is.null(time_start) && !is.null(time_end)) {
    specific_range <- normalized_data %>%
      filter(time_bin >= time_start & time_bin <= time_end) %>%
      group_by(neuron) %>%
      summarize(
        mean_spike_diff_SSC = mean(u_spike_SSC_in - u_spike_SSC_out, na.rm = TRUE),
        mean_spike_diff_PSC = mean(u_spike_PSC_in - u_spike_PSC_out, na.rm = TRUE),
        .groups = 'drop'
      )
  }
  
  return(list(
    neuron_data = neuron_data,
    u_neuron_data = u_neuron_data,
    normalized_data = normalized_data,
    diff_data = diff_data,
    specific_range = specific_range
  ))
}