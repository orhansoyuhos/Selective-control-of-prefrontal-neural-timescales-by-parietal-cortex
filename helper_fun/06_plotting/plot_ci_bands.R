#' Visualize Confidence Interval Bands by Neuron Group
#'
#' Creates a two-panel ggplot visualization showing the 95% confidence intervals
#' for both Short-tau and Long-tau neuron groups, with mathematical symbols in the legend.
#'
#' @param ci_data A data object structured like 'detectability_control', containing
#'   the nested CI data frames for SSC and PSC conditions for both neuron groups.
#' @param y_limits A numeric vector of length 2 for the y-axis limits (e.g., c(0, 1)).
#' @return A ggplot object.

plot_ci_bands <- function(ci_data, y_limits = c(0, 1.0)) {
  
  # Extract the CI data frames for each stimulus and neuron group combination
  ssc_short_ci <- ci_data$ssc$short$ci
  ssc_long_ci  <- ci_data$ssc$long$ci
  psc_short_ci <- ci_data$psc$short$ci
  psc_long_ci  <- ci_data$psc$long$ci
  
  # Combine into a single data frame for plotting using plotmath expressions for labels
  data_to_plot <- rbind(
    data.frame(ssc_short_ci, stimulus = "Single", group = "Short~tau"),
    data.frame(ssc_long_ci,  stimulus = "Single", group = "Long~tau"),
    data.frame(psc_short_ci, stimulus = "Popout", group = "Short~tau"),
    data.frame(psc_long_ci,  stimulus = "Popout", group = "Long~tau")
  )
  
  # Create ordered factors for correct panel and legend order
  data_to_plot$stimulus <- factor(data_to_plot$stimulus, levels = c("Single", "Popout"))
  data_to_plot$group    <- factor(data_to_plot$group, levels = c("Short~tau", "Long~tau"))
  
  # Define the color palette with plotmath-compatible names
  color_palette <- c("Short~tau" = "#3500FF", "Long~tau" = "#00CAFF")
  
  # Create the plot
  ci_plot <- ggplot(data_to_plot, aes(x = n_neurons)) +
    geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci, fill = group), alpha = 0.5) +
    geom_hline(yintercept = 0.5, linetype = "dashed", color = "black") +
    facet_wrap(~stimulus) +
    # Apply colors and parse labels for math expressions
    scale_fill_manual(
      values = color_palette,
      labels = function(l) parse(text = l)
    ) +
    theme_custom() +
    theme(
      strip.background = element_rect(fill = "white"),
      legend.position = c(0.98, 0),
      legend.justification = c("right", "bottom"),
      legend.title = element_blank(),
      legend.background = element_rect(fill = "transparent", colour = NA),
      legend.box.background = element_rect(fill = "transparent", colour = NA)
    ) +
    labs(
      x = "Number of neurons",
      y = "Decoding accuracy (%)"
    ) +
    scale_x_continuous(breaks = seq(0, 120, by = 30), limits = c(0, 120)) +
    scale_y_continuous(labels = function(x) x * 100, limits = y_limits)
  
  return(ci_plot)
}