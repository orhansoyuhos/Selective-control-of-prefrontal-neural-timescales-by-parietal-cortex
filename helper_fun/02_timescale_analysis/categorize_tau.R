#' Categorize Neurons by Intrinsic Timescale (tau)
#'
#' Splits a population of neurons into "shorter-tau" and "longer-tau" groups based
#' on a bimodality threshold derived from the density of tau values.
#'
#' @param tau_control A numeric vector of tau values from the control condition.
#' @param which_monkey A logical vector indicating the monkey for each neuron.
#' @param ... Additional arguments passed to `tau_density_hist`.
#' @seealso `tau_density_hist` which is required for this function to work.
#' @return A list containing indices for each monkey, the calculated threshold,
#'   indices for shorter- and longer-tau groups, and a logical group indicator vector.

categorize_tau <- function(tau_control, ...) {
  
  tau_subjects <- list(
    BothMonkeys = tau_control
  )
  
  monkey_JQ_hist <- tau_density_hist(tau_subjects$BothMonkeys, "Both Monkeys", ...)
  
  threshold_value <- monkey_JQ_hist$threshold
  shorter_group_c <- which(tau_control < threshold_value)
  longer_group_c <- which(tau_control >= threshold_value)
  group_indicator <- tau_control < threshold_value
  
  return(list(
    monkey_Q_indices = monkey_Q_indices,
    monkey_J_indices = monkey_J_indices,
    threshold_value = threshold_value,
    shorter_group_c = shorter_group_c,
    longer_group_c = longer_group_c,
    group_indicator = group_indicator
  ))
}