#' Plot Difference in Normalized Firing Rate
#'
#' Plots the difference in normalized firing rate (In-RF minus Out-RF) for
#' short- and long-tau neuron groups over time.
#'
#' @param neuron_ids_shorter A vector of neuron IDs for the short-tau group.
#' @param neuron_ids_longer A vector of neuron IDs for the long-tau group.
#' @param prefix A string indicating the stimulus condition ("SSC" or "PSC").
#' @param condi A string indicating the experimental condition ("c" for control, "i" for inactivation).
#' @param spike_data The main list object containing all spike data.
#' @param time_points A vector of all possible time points in the experiment.
#' @param conversion_factor A factor to convert spike counts to firing rate.
#' @param R_data_img The file path to the directory containing experiment schematic images.
#' @param time_periods A data frame defining time periods to shade on the plot.
#' @param annotations A data frame defining text annotations for the plot.
#' @param x_limit A numeric vector of length 2 for the x-axis limits.
#' @return A ggplot object showing the difference curves.

plot_aggregated_spike_diff <- function(neuron_ids_shorter, neuron_ids_longer, prefix, condi,
                                       spike_data, time_points, conversion_factor, R_data_img, 
                                       time_periods, annotations, x_limit = c(-300, 470)) {
  
  my_image <- grid::rasterGrob(as.raster(png::readPNG(paste0(R_data_img, prefix, "_exp.png"))))
  
  data_type <- if (condi == "c") "spike_count_control" else "spike_count_inact"
  
  result_shorter <- get_aggregated_spike_data(
    neuron_ids = neuron_ids_shorter,                
    selected_time_points = time_points,
    data_type = data_type,
    spike_data = spike_data,
    all_time_points = time_points,      
    conversion_factor = conversion_factor
  )
  
  result_longer <- get_aggregated_spike_data(
    neuron_ids = neuron_ids_longer,                
    selected_time_points = time_points,
    data_type = data_type,
    spike_data = spike_data,
    all_time_points = time_points,      
    conversion_factor = conversion_factor
  )  

  aggregated_spike_shorter <- result_shorter$diff_data
  aggregated_spike_longer <- result_longer$diff_data
  
  aggregated_spike_shorter$group <- "Short_t"
  aggregated_spike_longer$group <- "Long_t"
  combined_data <- bind_rows(aggregated_spike_shorter, aggregated_spike_longer)
  combined_data$group <- factor(combined_data$group, levels=c("Short_t", "Long_t"))
  
  diff_col <- paste0("u_spike_diff_", prefix)
  SE_diff_col <- paste0("SE_spike_diff_", prefix)
  
  combined_data <- combined_data %>%
    mutate(
      ymin = .data[[diff_col]] - .data[[SE_diff_col]],
      ymax = .data[[diff_col]] + .data[[SE_diff_col]]
    )
  
  if (prefix == "SSC") {
    transient_period <- "#D55C7D"
    sustained_period <- "#BAD55C"
  } else if (prefix == "PSC") {
    transient_period <- "#5CD5B4"
    sustained_period <- "#FF7F50"
  }
  
  neuron_group_labels <- c("Short_t" = expression("Short-" * tau), "Long_t"  = expression("Long-" * tau))
  
  f_psth <- ggplot(combined_data, aes(x = time_bin)) +
    geom_rect(data = time_periods, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = fill), inherit.aes = FALSE, alpha = 0.4) +
    geom_rect(aes(xmin = 50, xmax = 200, ymin = -0.5, ymax = 0), fill = transient_period, alpha = 0.9) +
    geom_rect(aes(xmin = 200, xmax = 500, ymin = -0.5, ymax = 0), fill = sustained_period, alpha = 0.9) +
    geom_ribbon(data = subset(combined_data, group == "Short_t"), aes(x = time_bin, ymin = ymin, ymax = ymax), fill = "#3500FF", alpha = 0.3, inherit.aes = FALSE) +
    geom_ribbon(data = subset(combined_data, group == "Long_t"), aes(x = time_bin, ymin = ymin, ymax = ymax), fill = "#00CAFF", alpha = 0.3, inherit.aes = FALSE) +
    geom_line(data = subset(combined_data, group == "Short_t"), aes(y = .data[[diff_col]], color = group), size = 2) +
    geom_line(data = subset(combined_data, group == "Long_t"), aes(y = .data[[diff_col]], color = group), size = 2) +
    scale_color_manual(values = c("Short_t" = "#3500FF", "Long_t" = "#00CAFF"), labels = neuron_group_labels, guide = guide_legend(title = NULL)) +
    geom_label(data = annotations, aes(x = x, y = y, label = label), vjust = 0.5, hjust = 0.5, size = 8, color = "gray20", fill = "white", label.size = 0, label.padding = unit(0.2, "lines")) +
    labs(x = "Time (ms)", y = expression(atop(Delta ~ "Normalized firing rate", "(In RF - out RF)"))) +
    scale_fill_identity(guide = "none") +
    scale_x_continuous(breaks = c(-300, 0, 50, 200, 500)) +
    coord_cartesian(ylim = c(0, 8), xlim = x_limit) +
    theme_custom() +
    theme(legend.position = c(0.21, 0.80)) +
    annotation_custom(my_image, xmin = 130, xmax = 480, ymin = 4.6, ymax = 7.8)
  
  return(f_psth)
}