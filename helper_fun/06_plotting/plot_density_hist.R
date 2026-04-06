#' Plot Distribution
#'
#' Creates a histogram and overlaid density curve
#'
#' @param data_1 A list of values.
#' @param label_1 A character string label for the condition.
#' @param color The color to use for the plot.
#' @param show_legend A logical indicating whether to display the legend.
#' @param legend_pos A numeric vector of length 2 specifying the legend position.
#' @param x_label A character string for the x-axis label.
#' @param x_break A numeric vector for x-axis breaks.
#' @param y_break A numeric vector for y-axis breaks.
#' @param y_lim A numeric vector of length 2 specifying the y-axis limits.
#' @param x_intercept A numeric value for a vertical line.
#' @param x_intercept_label A character string to label the x_intercept line.
#' @param hist_alpha A numeric value for histogram transparency.
#' @param show_stats A logical indicating whether to display mean and median.
#' @return A ggplot object.

plot_density_hist <- function(data_1, label_1, color,
                              show_legend = TRUE,
                              legend_pos = c(0.85, 0.99),
                              x_label = "x_label",
                              x_break = waiver(),
                              y_break = waiver(),
                              y_lim = waiver(),
                              x_intercept = 0,
                              x_intercept_label = "",
                              hist_alpha = 0.1,
                              show_stats = FALSE
) {
  
  data_long <- data.frame(
    value = data_1,
    group = rep(label_1, length(data_1))
  )
  
  x_intercept <- round(x_intercept, 2)
  group_colors <- setNames(c(color), c(label_1))
  
  figure_hist_density <- ggplot(data_long, aes(x=value)) +
    geom_histogram(aes(y=..density.., fill=group, color=group), alpha = hist_alpha, position="identity", bins=50) +
    geom_density(aes(color=group), alpha=0.9, size = 1.8) +
    geom_vline(aes(xintercept=x_intercept), color="gray20", linetype="dashed", size = 1) +
    scale_fill_manual(values = group_colors) +
    scale_color_manual(values = group_colors) +
    labs(x=x_label, y="Probability density") +
    theme_custom() +
    scale_x_continuous(breaks = x_break) +
    scale_y_continuous(breaks = y_break, limits = y_lim)
  
  if (show_stats) {
    mean_val <- round(mean(data_1, na.rm = TRUE), 2)
    median_val <- round(median(data_1, na.rm = TRUE), 2)
    stats_label <- paste("Mean =", mean_val, "\nMedian =", median_val)
    
    figure_hist_density <- figure_hist_density +
      annotate("text", x = Inf, y = Inf, label = stats_label, 
               hjust = 1.1, vjust = 1.2, color = "gray20", size = 7)
  }
  
  if (x_intercept_label != "") {
    figure_hist_density <- figure_hist_density +
      annotate("text", x = x_intercept, y = Inf, label = paste0(x_intercept_label, " = ",  x_intercept), 
               vjust = 8, hjust = -0.1, color = "gray20", size = 7)
  }
  
  if (show_legend) {
    figure_hist_density <- figure_hist_density +
      theme(
        legend.position = legend_pos,
        legend.title = element_blank())
  } else {
    figure_hist_density <- figure_hist_density +
      theme(legend.position="none")
  }
  
  return(figure_hist_density)
}