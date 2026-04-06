#' Sample and Combine Trials for a Single Neuron
#'
#' A helper function that samples a specified number of trials from both 'in-RF'
#' and 'out-RF' conditions for a single neuron and then combines them.
#'
#' @param neuron_data_in A matrix of trials for the 'in-RF' condition (trials x time).
#' @param neuron_data_out A matrix of trials for the 'out-RF' condition (trials x time).
#' @param trials_to_sample The number of trials to sample from each condition.
#' @return A combined matrix of sampled trials.

sample_min_trials <- function(neuron_data_in, neuron_data_out, trials_to_sample) {
  sampled_in <- neuron_data_in[sample(nrow(neuron_data_in), trials_to_sample), ]
  sampled_out <- neuron_data_out[sample(nrow(neuron_data_out), trials_to_sample), ]
  rbind(sampled_in, sampled_out)
}