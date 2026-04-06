#' Find Visual Onset Latencies for Neurons
#'
#' Detects the onset of visual responses for a set of neurons by identifying when
#' the firing rate significantly exceeds a baseline level for a consecutive number of bins.
#'
#' @param spike_data The main list object containing all spike data, structured by condition and trial type.
#' @param neuron_indices A vector of neuron indices to analyze.
#' @param condi The experimental condition (e.g., "spike_count_control_c").
#' @param sti_type The trial type (e.g., "trials_spike_SSC_in").
#' @param baseline_start The starting bin index for the baseline period.
#' @param baseline_end The ending bin index for the baseline period.
#' @param post_stim_start The starting bin index for the post-stimulus period.
#' @param post_stim_end The ending bin index for the post-stimulus period.
#' @param bin_duration The duration of each time bin in milliseconds.
#' @param bin_aggregation_factor The number of bins to average together.
#' @param threshold_multiplier The number of standard deviations above the baseline mean to set the threshold.
#' @param min_consecutive_bins The minimum number of consecutive bins that must exceed the threshold to be considered a response.
#' @return A list containing a vector of `visual_onset_times` and a `summary` list with statistics.

find_visual_onsets <- function(spike_data, neuron_indices, condi, sti_type,
                               baseline_start = 1, baseline_end = 29,
                               post_stim_start = 30, post_stim_end = 80,
                               bin_duration = 10,
                               bin_aggregation_factor = 1,
                               threshold_multiplier = 2,
                               min_consecutive_bins = 2) {
  
  adjusted_baseline_start <- ceiling(baseline_start / bin_aggregation_factor)
  adjusted_baseline_end <- ceiling(baseline_end / bin_aggregation_factor)
  adjusted_post_stim_start <- ceiling(post_stim_start / bin_aggregation_factor)
  adjusted_post_stim_end <- ceiling(post_stim_end / bin_aggregation_factor)
  adjusted_bin_duration <- bin_duration * bin_aggregation_factor
  
  aggregate_bins <- function(data, factor) {
    num_bins <- ncol(data)
    aggregated <- matrix(NA, nrow = nrow(data), ncol = ceiling(num_bins / factor))
    for (i in seq(1, num_bins, by = factor)) {
      cols <- i:(i + factor - 1)
      cols <- cols[cols <= num_bins]
      aggregated[, ceiling(i / factor)] <- rowMeans(data[, cols, drop = FALSE], na.rm = TRUE)
    }
    return(aggregated)
  }
  
  visual_onset_times <- c()
  
  for (neuron_idx in neuron_indices) {
    neuron_data <- spike_data[[condi]][[sti_type]][[neuron_idx]]
    
    if (is.null(dim(neuron_data)) || length(dim(neuron_data)) != 2) {
      cat(paste("Skipping neuron", neuron_idx, ": invalid data.\n"))
      visual_onset_times <- c(visual_onset_times, NA) # Ensure vector length matches
      next
    }
    
    neuron_data <- aggregate_bins(neuron_data, bin_aggregation_factor)
    baseline_data <- neuron_data[, adjusted_baseline_start:adjusted_baseline_end]
    
    mean_baseline <- colMeans(baseline_data, na.rm = TRUE)
    mean_post_stim <- colMeans(neuron_data[, adjusted_post_stim_start:adjusted_post_stim_end], na.rm = TRUE)
    
    baseline_mean <- mean(mean_baseline, na.rm = TRUE)
    baseline_sd <- sd(mean_baseline, na.rm = TRUE)
    threshold <- baseline_mean + threshold_multiplier * baseline_sd
    
    significant_bins <- mean_post_stim > threshold
    runs <- rle(significant_bins)
    consecutive_significant <- which(runs$values & runs$lengths >= min_consecutive_bins)
    
    if (length(consecutive_significant) > 0) {
      first_run_idx <- consecutive_significant[1]
      start_bin <- if(first_run_idx > 1) sum(runs$lengths[1:(first_run_idx - 1)]) + 1 else 1
      visual_onset_ms <- (adjusted_post_stim_start + start_bin - 1 - adjusted_baseline_end) * adjusted_bin_duration
    } else {
      visual_onset_ms <- NA
    }
    visual_onset_times <- c(visual_onset_times, visual_onset_ms)
  }
  
  neurons_with_onset_indices <- neuron_indices[!is.na(visual_onset_times)]
  
  return(list(
    visual_onset_times = visual_onset_times,
    summary = list(
      total_neurons = length(neuron_indices),
      neurons_with_onset_indices = neurons_with_onset_indices,
      with_onset = sum(!is.na(visual_onset_times)),
      without_onset = sum(is.na(visual_onset_times)),
      mean_onset_time = mean(visual_onset_times, na.rm = TRUE),
      median_onset_time = median(visual_onset_times, na.rm = TRUE)
    )
  ))
}