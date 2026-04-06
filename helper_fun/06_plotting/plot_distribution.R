#' Plot Histogram and Density of a Distribution
#'
#' Creates a histogram with an overlaid kernel density curve for a numeric vector.
#' The legend will include the sample size (N).
#' It can also display a line for the median of the distribution.
#'
#' @param data_vector A numeric vector of values.
#' @param group_name A character string label for the data, used as the base for the legend.
#' @param plot_color The color to use for the plot elements.
#' @param y_max (Optional) The maximum value for the y-axis.
#' @param x_axis_label (Optional) A custom label for the x-axis.
#' @param show_median A logical indicating whether to show a vertical line for the median.
#' @return A ggplot object.

plot_distribution <- function(data_vector, group_name,
                                   plot_color = "#004BFF", y_max = NA,
                                   x_axis_label = "Value",
                                   show_median = FALSE) {
  
  n_size <- sum(!is.na(data_vector))
  legend_label <- paste0(group_name, "\n(n = ", n_size, ")")
  plot_data <- data.frame(value = data_vector, group = legend_label)
  
  p <- ggplot(plot_data, aes(x = value)) +
    geom_histogram(aes(y = after_stat(density), fill = group), position = "identity",
                   alpha = 0.5, bins = 20) +
    geom_density(aes(color = group), alpha = 0.8, linewidth = 2.5, adjust = 1) +
    scale_fill_manual(values = c(plot_color)) +
    scale_color_manual(values = c(plot_color)) +
    labs(x = x_axis_label, y = "Probability density") +
    theme_custom() +
    theme(
      legend.position = c(0.85, 0.95),
      legend.title = element_blank() 
    )
  
  if (show_median) {
    median_val <- median(data_vector, na.rm = TRUE)
    p <- p +
      annotate("segment", x = median_val, xend = median_val, y = 0, yend = Inf,
               color = "black", linetype = "dotted", linewidth = 1.5)
  }
  
  if (!is.na(y_max) && !is.nan(y_max)) {
    p <- p +
      scale_y_continuous(breaks = c(0, y_max), limits = c(0, y_max))
  }
  
  return(p)
}