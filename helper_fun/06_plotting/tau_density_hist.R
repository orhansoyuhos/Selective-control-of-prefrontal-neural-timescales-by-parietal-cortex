#' Plot Histogram and Density of a Bimodal Distribution
#'
#' Creates a histogram with an overlaid kernel density curve for a distribution
#' of values.
#'
#' @param tau A numeric vector of timescale values.
#' @param subj_group A character string for the group name, used in the legend.
#' @param color_str The color to use for the main plot elements.
#' @param y_max (Optional) The maximum value for the y-axis.
#' @param x_label (Optional) A custom label for the x-axis.
#' @param x_ticks (Optional) A numeric vector of values to use for x-axis ticks.
#'   If NULL (default), ggplot's default ticks are used.
#' @param x_range (Optional) A numeric vector of two values for the x-axis range
#'   (e.g., c(0, 120)). If NULL (default), the range is determined automatically.
#' @param show_medians A logical value. If TRUE, shows dotted vertical lines for
#'   the median of each sub-group (below and above the threshold).
#' @param show_dip A logical value. If TRUE, shows a dashed vertical line at
#'   the calculated bimodality threshold.
#' @param show_group A logical value. If TRUE, adds colored rectangles below
#'   the x-axis to indicate the two sub-groups defined by the threshold.
#' @param bins The number of bins to use for the histogram.
#' @return A list containing the ggplot object `plot` and the calculated `threshold`.

tau_density_hist <- function(tau, subj_group,
                             color_str="#004BFF", y_max = NA,
                             x_label = expression(paste("Intrinsic timescale, ", tau, " (ms)")),
                             x_ticks = NULL,
                             x_range = NULL,
                             show_medians = FALSE,
                             show_dip = TRUE,
                             show_group = FALSE,
                             bins = 20) {
  
  result <- find_threshold(tau, subj_group)
  data_long <- result$data_long
  threshold <- result$threshold
  
  median_below <- median(tau[tau <= threshold])
  median_above <- median(tau[tau > threshold])
  
  figure_hist_density <- ggplot(data_long, aes(x=value)) +
    geom_histogram(aes(y=..density.., fill=group), position="identity",
                   alpha=0.5, bins=bins) +
    geom_density(aes(color=group), alpha=0.8, size = 2.5, adjust = 1) +
    scale_fill_manual(values = c(color_str)) +
    scale_color_manual(values = c(color_str)) +
    labs(x=x_label, y="Probability density") +
    theme_custom() +
    theme(
      legend.position = c(0.85, 0.95),
      legend.title = element_blank()
    )
  
  if (show_dip) {
    figure_hist_density <- figure_hist_density + geom_segment(x=threshold, xend=threshold, y=0,
                                                              yend=Inf, color="black",
                                                              linetype="dashed", size = 1.5)
  }
  
  if (show_medians) {
    line_y_end <- if (!is.na(y_max)) y_max else Inf
    
    figure_hist_density <- figure_hist_density +
      annotate("segment", x = median_below, xend = median_below, y = 0, yend = line_y_end,
               color = "black", linetype = "dotted", size = 1.5) +
      annotate("segment", x = median_above, xend = median_above, y = 0, yend = line_y_end,
               color = "black", linetype = "dotted", size = 1.5)
  }
  
  if (show_group) {
    figure_hist_density <- figure_hist_density +
      annotate("rect", xmin = -Inf, xmax = threshold, ymin = -Inf, ymax = 0,
               fill = "#3500FF", alpha = 0.6) +
      annotate("rect", xmin = threshold, xmax = Inf, ymin = -Inf, ymax = 0,
               fill = "#00CAFF", alpha = 0.6)
  }
  
  # Add custom x-axis ticks and/or limits if provided
  if (!is.null(x_ticks) || !is.null(x_range)) {
    figure_hist_density <- figure_hist_density +
      scale_x_continuous(breaks = x_ticks, limits = x_range)
  }
  
  if (!is.na(y_max) && !is.nan(y_max)) {
    # If x_ticks or x_range were set, we add a y-scale.
    if (!is.null(x_ticks) || !is.null(x_range)) {
      figure_hist_density <- figure_hist_density +
        scale_y_continuous(breaks = c(0, y_max), limits = c(0, y_max))
    } else {
      # If no x-scale was added, use coord_cartesian to avoid potential conflicts.
      figure_hist_density <- figure_hist_density +
        coord_cartesian(ylim = c(0, y_max)) +
        scale_y_continuous(breaks = c(0, y_max))
    }
  }
  
  return(list(plot = figure_hist_density, threshold = threshold))
}
