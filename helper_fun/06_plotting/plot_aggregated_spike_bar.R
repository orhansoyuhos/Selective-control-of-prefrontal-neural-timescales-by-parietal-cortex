#' Plot Aggregated Spike Data as a Bar Plot (PSTH)
#'
#' Creates a peri-stimulus time histogram (PSTH) as a bar plot for a given set
#' of neurons, comparing firing rates for "In-RF" and "Out-RF" conditions.
#'
#' @param neuron_id A numeric vector of neuron IDs to include in the average.
#' @param prefix A string indicating the stimulus condition ("SSC" or "PSC").
#' @param bin_width The width of the bins in milliseconds.
#' @param condi A string indicating the experimental condition ("c" for control, "i" for inactivation).
#' @param x_limit A numeric vector of length 2 for the x-axis limits.
#' @param spike_data The main list object containing all spike data.
#' @param time_points A vector of all possible time points in the experiment.
#' @param conversion_factor A factor to convert spike counts to firing rate (e.g., spikes/sec).
#' @param R_data_img The file path to the directory containing experiment schematic images.
#' @param time_periods A data frame defining time periods to shade on the plot.
#' @param annotations A data frame defining text annotations for the plot.
#' @return A ggplot object representing the PSTH.

plot_aggregated_spike_bar <- function(neuron_id, prefix, condi, bin_width,
                                      spike_data, time_points, conversion_factor,
                                      R_data_img, time_periods, annotations,
                                      x_limit = c(-300, 500)) {
  
  img_stimulus_in <- grid::rasterGrob(as.raster(png::readPNG(paste0(R_data_img, prefix, "_exp_in.png"))))
  img_baseline <- grid::rasterGrob(as.raster(png::readPNG(paste0(R_data_img, "baseline_exp.png"))))
  
  data_type <- if (condi == "c") "spike_count_control" else "spike_count_inact"
  
  aggregated_spike <- get_aggregated_spike_data(
    neuron_ids = neuron_id,                
    selected_time_points = time_points,
    data_type = data_type,
    spike_data = spike_data,
    all_time_points = time_points,      
    conversion_factor = conversion_factor
  )$u_neuron_data
  
  aggregated_spike$group <- "Units"
  
  f_psth <- ggplot(aggregated_spike, aes(x=time_bin)) +
    geom_rect(data=time_periods, aes(xmin=start, xmax=end, ymin=-Inf, ymax=+Inf,
                                     fill=fill), inherit.aes=FALSE, alpha=0.5) +
    labs(x="Time (ms)", y="Spikes per second") +
    scale_fill_identity(guide="none") +
    coord_cartesian(ylim = c(0, 100), xlim = x_limit) +
    scale_x_continuous(breaks=c(-300, 0, 50, 200, 500)) +
    
    annotate("segment", x = 0, xend = 0, y = 0, yend = 30,
             linetype = "dashed", color = "gray20", linewidth = 0.5) +
    annotate("text", x = 0, y = 30, label = "Onset", vjust = -0.5, size = 6) +
    
    geom_bar(data=subset(aggregated_spike, group == "Units"),
             aes(y=get(paste0("u_spike_", prefix, "_in")), fill="In-RF"),
             stat="identity", width=bin_width, position=position_dodge(width=bin_width),
             alpha=0.9) +
    geom_bar(data=subset(aggregated_spike, group == "Units"),
             aes(y=get(paste0("u_spike_", prefix, "_out")), fill="Out-RF"),
             stat="identity", width=bin_width, position=position_dodge(width=bin_width),
             alpha=0.9) +
    
    scale_fill_manual(
      values = c("In-RF" = "#3498db", "Out-RF" = "#B8B8B8", "#F0F0F0" = "#F0F0F0"),
      breaks = c("In-RF", "Out-RF"),
      guide = guide_legend(title = NULL)
    ) +
    
    annotation_custom(img_stimulus_in, xmin = 275 - 145, xmax = 275 + 155, ymin = 55, ymax = 105) +
    annotation_custom(img_baseline, xmin = -150 - 100, xmax = -150 + 100, ymin = 70, ymax = 100) +
    
    geom_label(data=annotations, aes(x=x, y=y, label=label),
               vjust=0.5, hjust=0.5, size=7, color="gray20",
               fill="white", label.size=0, label.padding=unit(0.2, "lines")) +
    
    theme_custom() +
    theme(
      legend.position = c(0.09, 0.72),
      legend.justification = c(0, 1)
    )
  return(f_psth)
}