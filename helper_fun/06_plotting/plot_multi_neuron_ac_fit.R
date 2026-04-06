
#' Plot Autocorrelation Fits with Legend instead of Facet Titles
#'
#' Creates a faceted plot for multiple neurons with a common y-axis.
#' This version removes the facet titles and uses a global legend for identification.
#'
#' @param neuron_ids A numeric vector of neuron IDs to plot.
#' @param neuron_names A character vector of names for each neuron.
#' @param ac_data A data frame containing autocorrelation values.
#' @param colors A character vector with a color for each corresponding neuron.
#' @param y_break A numeric vector for y-axis tick locations.
#' @param maxTimeLag The maximum time lag (in bins) used in the AC calculation.
#' @param bin_size The size of the time bins in milliseconds.
#' @param ncol An integer specifying the number of columns for the facet wrap.
#' @return A ggplot object.

plot_multi_neuron_ac_fit <- function(neuron_ids, neuron_names, ac_data, colors, y_break, maxTimeLag, bin_size, ncol = 2) {
  
  
  plot_list <- list()
  
  # Determine common y-axis limits from all data first
  all_raw_data_list <- lapply(seq_along(neuron_ids), function(i) {
    ac_values <- as.numeric(unlist(ac_data[neuron_ids[i], 2:maxTimeLag]))
    time_lags <- seq(from = 1, to = length(ac_values), by = 1)
    time_points <- time_lags * bin_size
    data.frame(Time = time_points, Value = ac_values)
  })
  combined_all_raw <- do.call(rbind, all_raw_data_list)
  y_min <- min(combined_all_raw$Value, na.rm = TRUE)
  y_max <- max(y_break)
  
  for (i in seq_along(neuron_ids)) {
    neuron_id <- neuron_ids[i]
    neuron_name <- neuron_names[i]
    neuron_color <- colors[i]
    
    ac_values <- as.numeric(unlist(ac_data[neuron_id, 2:maxTimeLag]))
    time_lags <- seq(from = 1, to = length(ac_values), by = 1)
    time_points <- time_lags * bin_size
    
    raw_data <- data.frame(Time = time_points, Value = ac_values, Neuron = neuron_name)
    
    # Fitting logic
    s_a_start <- 0.5; s_tau_start <- max(time_points) / 2; s_b_start <- 0.25
    s_lower_bounds <- c(a = 0, tau = 1, b = 0)
    s_upper_bounds <- c(a = 1, tau = max(time_points), b = 0.5)
    idx_max <- which.max(ac_values)
    data_from_max <- ac_values[idx_max:length(ac_values)]
    time_points_from_max <- time_points[idx_max:length(time_points)]
    fit_model <- nlsLM(
      data_from_max ~ single_exp(time_points_from_max, a, tau, b),
      start = list(a = s_a_start, tau = s_tau_start, b = s_b_start),
      lower = s_lower_bounds, upper = s_upper_bounds, algorithm = "LM"
    )
    predicted_data <- data.frame(Time = time_points_from_max, Predicted = predict(fit_model))
    
    # Get tau value for the vertical line and the annotation
    tau_val <- coef(fit_model)["tau"]
    vline_data <- data.frame(tau_value = tau_val)
    
    # Create the text label and position for the annotation
    annotation_data <- data.frame(
      x_pos = tau_val,
      y_pos = y_max * 0.45, 
      # Create a label to be parsed as a math expression
      label = paste0("tau == ", round(tau_val), "*' ms'")
    )
    
    # Create a separate plot for each neuron
    p <- ggplot(raw_data, aes(x = Time, y = Value, color = Neuron)) +
      geom_point(shape = 16, size = 6, alpha = 0.6) +
      geom_line(data = predicted_data, aes(x = Time, y = Predicted), color = "black", linewidth = 1.5, inherit.aes = FALSE) +
      geom_vline(data = vline_data, aes(xintercept = tau_value), color = "gray20", linetype = "dashed", linewidth = 1) +
      # Add the text annotation for the tau value
      geom_text(
        data = annotation_data,
        aes(x = x_pos, y = y_pos, label = label),
        parse = TRUE, 
        inherit.aes = FALSE, 
        hjust = -0.1,
        size = 8
      ) +
      scale_color_manual(
        values = c(neuron_color),
        labels = parse(text = neuron_name),
        name = NULL
      ) +
      scale_y_continuous(breaks = y_break, limits = c(y_min, y_max)) +
      scale_x_continuous(expand = expansion(mult = c(0.05, 0.1))) +
      labs(x = "Time lag (ms)", y = if (i %% ncol == 1) "Autocorrelation value" else "") +
      theme_custom() +
      theme(
        legend.position = c(0.98, 0.98),
        legend.justification = c("right", "top")
      )
    
    # if (i %% ncol != 1) {
    #   p <- p + theme(
    #     axis.text.y = element_blank(),
    #     axis.ticks.y = element_blank()
    #   )
    # }
    
    plot_list[[i]] <- p
  }
  
  combined_plot <- wrap_plots(plot_list, ncol = ncol)
  
  return(combined_plot)
}
