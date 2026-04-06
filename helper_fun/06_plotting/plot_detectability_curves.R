#' Plot Detectability Curves with Bottom Significance Markers (REVISED)
#'
#' Plots detectability decoding accuracy by showing the mean performance as a
#' line and the 95% confidence interval as a shaded ribbon. This version
#' removes the chance level plot and moves significance markers to the bottom.
#'
#' @param data A list containing the processed decoding results.
#' @param stimuli_type The stimulus type ("Single" or "Popout").
#' @param period The analysis period ("transient" or "sustained").
#' @param y_label The label for the y-axis.
#' @param y_breaks A numeric vector for y-axis ticks.
#' @param y_limits A numeric vector for y-axis limits.
#' @param plot_title The main title for the plot.
#' @return A ggplot object.

plot_detectability_curves <- function(data, stimuli_type, period,
                                      y_label, y_breaks, y_limits,
                                      plot_title = "") {
  
  # Helper function to calculate mean and confidence intervals
  prepare_data <- function(df, group) {
    if (nrow(df) == 0 || ncol(df) <= 1) {
      return(data.frame(n_neurons = numeric(), Value = numeric(), CI = numeric(), 
                        Group = character(), Lower = numeric(), Upper = numeric()))
    }
    neuron_counts <- df$n_neurons
    iteration_data <- df[, setdiff(names(df), "n_neurons")]
    
    means <- rowMeans(iteration_data, na.rm = TRUE) * 100
    se <- apply(iteration_data, 1, function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))) * 100
    ci <- 1.96 * se
    
    data_frame <- data.frame(n_neurons = neuron_counts, Value = means, CI = ci, Group = group)
    data_frame$Lower <- data_frame$Value - data_frame$CI
    data_frame$Upper <- data_frame$Value + data_frame$CI
    data_frame$Group <- factor(data_frame$Group, levels = c("Short", "Long"))
    return(data_frame)
  }
  
  # Prepare the summarized data for plotting
  data_short <- prepare_data(data$short$processed[[period]], "Short")
  data_long  <- prepare_data(data$long$processed[[period]], "Long")
  all_data <- rbind(data_short, data_long)
  
  # Prepare significance data
  short_iterations <- data$short$processed[[period]]
  long_iterations  <- data$long$processed[[period]]
  common_neurons <- intersect(short_iterations$n_neurons, long_iterations$n_neurons)
  
  sig_data <- data.frame(n_neurons = common_neurons, p_value = NA_real_)
  
  for (n in common_neurons) {
    short_vals <- unlist(subset(short_iterations, n_neurons == n)[, -1])
    long_vals  <- unlist(subset(long_iterations, n_neurons == n)[, -1])
    if (length(short_vals) > 1 && length(long_vals) > 1) {
      sig_data[sig_data$n_neurons == n, "p_value"] <- wilcox.test(short_vals, long_vals)$p.value
    }
  }
  
  sig_data$p_adjusted <- p.adjust(sig_data$p_value, method = "BH")
  sig_data$Significance <- ifelse(!is.na(sig_data$p_adjusted) & sig_data$p_adjusted < 0.05, "Significant", "Not Significant")
  
  # Determine color for significance markers
  marker_color <- if (stimuli_type == "Single" && period == "transient") "#D55C7D"
  else if (stimuli_type == "Single" && period == "sustained") "#BAD55C"
  else if (stimuli_type == "Popout" && period == "transient") "#5CD5B4"
  else "#FF7F50"
  
  p <- ggplot() +
    # Plot the confidence interval ribbon and mean line
    geom_ribbon(data = all_data, aes(x = n_neurons, ymin = Lower, ymax = Upper, fill = Group), alpha = 0.3) +
    geom_line(data = all_data, aes(x = n_neurons, y = Value, color = Group), size = 1.2) +
    
    # Labels and scales
    labs(x = "Number of neurons", y = y_label, title = plot_title) +
    scale_x_continuous(breaks = seq(0, 120, by = 40), limits = c(0, 120)) +
    scale_y_continuous(name = y_label, breaks = y_breaks, limits = y_limits) +
    scale_color_manual(values = c("Short" = "#3500FF", "Long" = "#00CAFF"),
                       labels = c("Short" = expression("Short-" * tau), "Long" = expression("Long-" * tau))) +
    scale_fill_manual(values = c("Short" = "#3500FF", "Long" = "#00CAFF"),
                      labels = c("Short" = expression("Short-" * tau), "Long" = expression("Long-" * tau))) +
    theme_custom() +
    theme(legend.position = c(0.97, 0.08), 
          legend.justification = c("right", "bottom"),
          legend.title = element_blank(),
          legend.background = element_rect(fill = "transparent", color = NA),
          plot.title = element_text(hjust = 0.5)) +
    
    # Themed significance markers moved to the BOTTOM of the plot
    geom_segment(data = sig_data[sig_data$Significance == "Significant", ],
                 aes(x = n_neurons, xend = n_neurons,
                     y = y_limits[1], # Start from the bottom
                     yend = y_limits[1] + (y_limits[2] - y_limits[1]) / 44), # Draw upwards
                 color = marker_color, size = 1, inherit.aes = FALSE)
  
  return(p)
}

