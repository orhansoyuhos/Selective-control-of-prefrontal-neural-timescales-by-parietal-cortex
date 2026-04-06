#' Plot Autocorrelation Fits for Individual Neurons
#'
#' Creates a faceted plot showing the autocorrelation function and exponential
#' fit for a selection of individual neurons, comparing control and inactivation conditions.
#'
#' @param neuron_ids A numeric vector of neuron IDs to plot.
#' @param neuron_names A character vector of names for each neuron (can include plotmath expressions).
#' @param control_ac A data frame of autocorrelation values for the control condition.
#' @param inactivation_ac A data frame of autocorrelation values for the inactivation condition.
#' @param y_break A numeric vector for y-axis tick locations.
#' @param maxTimeLag The maximum time lag (in bins) used in the AC calculation.
#' @param bin_size The size of the time bins in milliseconds.
#' @return A ggplot object with faceted plots for each neuron.

compare_neuron_ac <- function(neuron_ids, neuron_names, control_ac, inactivation_ac, y_break, maxTimeLag, bin_size) {
  
  neuron_data_list <- list()
  predicted_data_list <- list()
  vline_data_list <- list()
  y_min <- Inf
  y_max <- -Inf
  
  for (i in seq_along(neuron_ids)) {
    neuron_id <- neuron_ids[i]
    
    data_control <- as.numeric(unlist(control_ac[neuron_id, 2:maxTimeLag]))
    data_inactivation <- as.numeric(unlist(inactivation_ac[neuron_id, 2:maxTimeLag]))
    time_lags <- seq(from = 1, to = length(data_control), by = 1)
    time_points <- time_lags * bin_size
    
    s_a_start <- 0.5; s_tau_start <- max(time_points) / 2; s_b_start <- 0.25
    s_lower_bounds <- c(a = 0, tau = 1, b = 0)
    s_upper_bounds <- c(a = 1, tau = max(time_points), b = 0.5)
    
    # Fit Control Data
    idx_max_c <- which.max(data_control)
    data_control_from_max <- data_control[idx_max_c:length(data_control)]
    time_points_from_max_c <- time_points[idx_max_c:length(time_points)]
    fit_control <- nlsLM(
      data_control_from_max ~ single_exp(time_points_from_max_c, a, tau, b),
      start = list(a = s_a_start, tau = s_tau_start, b = s_b_start),
      lower = s_lower_bounds, upper = s_upper_bounds, algorithm = "LM"
    )
    predicted_control <- predict(fit_control) # Predict on the fitted data subset
    
    # Fit Inactivation Data
    idx_max_i <- which.max(data_inactivation)
    data_inacti_from_max <- data_inactivation[idx_max_i:length(data_inactivation)]
    time_points_from_max_i <- time_points[idx_max_i:length(time_points)]
    fit_inactivation <- nlsLM(
      data_inacti_from_max ~ single_exp(time_points_from_max_i, a, tau, b),
      start = list(a = s_a_start, tau = s_tau_start, b = s_b_start),
      lower = s_lower_bounds, upper = s_upper_bounds, algorithm = "LM"
    )
    predicted_inactivation <- predict(fit_inactivation) # Predict on the fitted data subset
    
    tau_control <- coef(fit_control)["tau"]
    tau_inactivation <- coef(fit_inactivation)["tau"]
    
    # Data frame for raw data points
    neuron_data_list[[i]] <- data.frame(
      Time = rep(time_points, 2),
      Value = c(data_control, data_inactivation),
      Condition = factor(c(rep("Control", length(data_control)), rep("Inactivation", length(data_inactivation)))),
      Neuron = neuron_names[i]
    )
    
    # Data frame for predicted lines (ensures matching lengths)
    predicted_data_list[[i]] <- rbind(
      data.frame(Time = time_points_from_max_c, Predicted = predicted_control, Condition = "Control", Neuron = neuron_names[i]),
      data.frame(Time = time_points_from_max_i, Predicted = predicted_inactivation, Condition = "Inactivation", Neuron = neuron_names[i])
    )
    
    vline_data_list[[i]] <- data.frame(
      tau_control = tau_control, tau_inactivation = tau_inactivation, Neuron = neuron_names[i]
    )
    
    y_min <- min(y_min, min(c(data_control, data_inactivation), na.rm = TRUE))
    y_max <- max(y_max, max(c(data_control, data_inactivation), na.rm = TRUE))
  }
  
  neuron_data_combined <- do.call(rbind, neuron_data_list)
  predicted_data_combined <- do.call(rbind, predicted_data_list)
  vline_data_combined <- do.call(rbind, vline_data_list)
  
  neuron_data_combined$Neuron <- factor(neuron_data_combined$Neuron, levels = neuron_names)
  predicted_data_combined$Neuron <- factor(predicted_data_combined$Neuron, levels = neuron_names)
  vline_data_combined$Neuron <- factor(vline_data_combined$Neuron, levels = neuron_names)
  
  p <- ggplot(neuron_data_combined, aes(x = Time, y = Value, color = Condition)) +
    geom_point(aes(shape = Condition, size = Condition), alpha = 0.8) +
    geom_line(data = predicted_data_combined, aes(y = Predicted, color = Condition), size = 2, alpha = 0.8) +
    geom_vline(data = vline_data_combined, aes(xintercept = tau_control), color = "#004BFF", linetype = "dashed", size = 1.5) +
    geom_vline(data = vline_data_combined, aes(xintercept = tau_inactivation), color = "#00FF35", linetype = "dashed", size = 1.5) +
    scale_color_manual(values = c(Control = "#004BFF", Inactivation = "#00FF35")) +
    scale_shape_manual(values = c(Control = 16, Inactivation = 18)) +
    scale_size_manual(values = c(Control = 4.5, Inactivation = 5)) +
    scale_y_continuous(breaks = y_break, limits = c(y_min, y_max)) +
    scale_x_continuous(expand = expansion(mult = c(0.05, 0.1))) + 
    labs(x = "Time lag (ms)", y = "Autocorrelation value") +
    theme_custom() +
    theme(
      legend.position = c(0.94, 0.95),
      strip.background = element_rect(fill = "white"),
      panel.spacing.x = unit(1.5, "lines")
    ) +
    facet_wrap(~Neuron, ncol = 3, nrow = 2, labeller = label_parsed)
  
  return(p)
}