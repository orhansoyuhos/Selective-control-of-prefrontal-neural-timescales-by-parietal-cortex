#' Plot Autocorrelation Function and Fit for a Single Neuron
#'
#' For a single specified neuron, this function plots its autocorrelation values
#' against time lags and overlays the fitted single exponential decay curve.
#'
#' @param ac_values A data frame where rows are neurons and columns are autocorrelation values at different time lags.
#' @param neuron_id The row index of the neuron to plot.
#' @param maxTimeLag The maximum time lag (in bins) used in the AC calculation.
#' @param bin_size The size of the time bins in milliseconds.
#' @param y_limit The upper limit for the y-axis.
#' @param y_ticks A numeric vector for y-axis tick locations.
#' @return A ggplot object.

plot_neuron_ac <- function(ac_values, neuron_id, maxTimeLag, bin_size, y_limit = 0.18, y_ticks = c(0, 0.06, 0.12, 0.18)) {
  
  ac_neuron <- as.numeric(unlist(ac_values[neuron_id, 2:maxTimeLag]))
  
  time_lags <- seq(from = 1, to = length(ac_neuron), by = 1)
  time_points <- time_lags * bin_size
  
  s_a_start <- 0.5
  s_tau_start <- max(time_points) / 2
  s_b_start <- 0.25
  s_lower_bounds <- c(a = 0, tau = 1, b = 0)
  s_upper_bounds <- c(a = 1, tau = max(time_points), b = 0.5)
  
  idx_max <- which.max(ac_neuron)
  
  ac_neuron_from_max <- ac_neuron[idx_max:length(ac_neuron)]
  time_points_from_max <- time_points[idx_max:length(time_points)]
  time_lags_from_max <- time_lags[idx_max:length(time_lags)]
  
  fit_single <- nlsLM(ac_neuron_from_max ~ single_exp(time_points_from_max, a, tau, b),
                      start = list(a = s_a_start, tau = s_tau_start, b = s_b_start),
                      lower = s_lower_bounds,
                      upper = s_upper_bounds,
                      algorithm = "LM")
  
  predicted_values <- predict(fit_single, newdata = list(x = time_points))
  coefficients <- coef(fit_single)
  
  tau <- coefficients["tau"]
  a_value <- coefficients["a"]
  b_value <- coefficients["b"]
  a_times_b <- a_value * b_value
  
  formula_text <- "A * (exp^{-x/tau} + B)"
  
  neuron_data <- data.frame(
    Time = time_lags_from_max*10,
    Value = ac_neuron_from_max,
    Predicted = predicted_values,
    Neuron = as.factor(neuron_id)
  )
  
  p <- ggplot(neuron_data, aes(x = Time, y = Value)) +
    geom_point(color = "#3498db", size = 6) +
    geom_line(aes(y = Predicted), color = "black", size = 1.5) +
    scale_x_continuous(breaks = c(0, 100, 200, 300)) +
    scale_y_continuous(breaks = y_ticks) +
    labs(x = "Time lag (ms)", y = "Autocorrelation value") +
    theme_custom() +
    annotate("text", x = max(neuron_data$Time),
             y = y_limit,
             label = formula_text, parse = TRUE,
             hjust = 1, size = 10, family = "Arial") +
    geom_vline(aes(xintercept = tau), color = "gray20",
               linetype="dashed", size = 1) +
    geom_hline(aes(yintercept = a_times_b), color = "gray20",
               linetype="dashed", size = 1)
  
  return(p)
}