#' Plot Discriminability Curves with Full Data Distribution 
#' 
#' Plots decoding accuracy by showing the full distribution of resampling
#' results as jittered points, with the mean overlaid as a line.
#'
#' @param data A list containing the processed decoding results as data frames.
#' @param chance_ci_data A data frame with `n_neurons`, `lower_ci`, and `upper_ci` for chance level.
#' @param chance_level (Optional) The theoretical chance level accuracy to draw as a dashed line.
#' @param stimuli_type The stimulus type ("Single" or "Popout").
#' @param period The analysis period ("transient" or "sustained").
#' @param y_label The label for the primary y-axis.
#' @param y_breaks A numeric vector for primary y-axis ticks.
#' @param y_limits A numeric vector for primary y-axis limits.
#' @param plot_title The main title for the plot.
#' @return A ggplot object.

plot_discriminability_curves <- function(data, chance_ci_data = NULL, chance_level = NULL, stimuli_type, period,
                                         y_label, y_breaks, y_limits,
                                         plot_title = "") {
  
  # Helper function to reshape the wide iteration data into a long format for plotting
  prepare_raw_data <- function(df, group) {
    if (nrow(df) == 0 || ncol(df) <= 1) {
      return(data.frame(n_neurons = numeric(), iteration = character(), 
                        Accuracy = numeric(), Group = character()))
    }
    df_long <- tidyr::pivot_longer(df, 
                                   cols = -n_neurons, 
                                   names_to = "iteration", 
                                   values_to = "Accuracy")
    df_long$Group <- group
    return(df_long)
  }
  
  # Prepare the raw data for plotting
  data_short_raw <- prepare_raw_data(data$short$processed[[period]], "Short")
  data_long_raw  <- prepare_raw_data(data$long$processed[[period]], "Long")
  all_raw_data <- rbind(data_short_raw, data_long_raw)
  all_raw_data$Group <- factor(all_raw_data$Group, levels = c("Short", "Long"))
  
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
  
  # Determine the color for the significance markers
  marker_color <- if (stimuli_type == "Single" && period == "transient") "#D55C7D"
  else if (stimuli_type == "Single" && period == "sustained") "#BAD55C"
  else if (stimuli_type == "Popout" && period == "transient") "#5CD5B4"
  else "#FF7F50"
  
  p <- ggplot()
  
  # Add the chance-level CI ribbon
  if (!is.null(chance_ci_data)) {
    p <- p + geom_ribbon(data = chance_ci_data,
                         aes(x = n_neurons, ymin = lower_ci * 100, ymax = upper_ci * 100),
                         fill = "gray90", alpha = 0.7)
  }
  
  p <- p +
    # Plot all individual iteration points with transparency
    geom_jitter(data = all_raw_data, 
                aes(x = n_neurons, y = Accuracy * 100, color = Group),
                width = 0.5, alpha = 0.02, size = 0.8, shape = 16) +
    # Overlay the mean line using stat_summary
    stat_summary(data = all_raw_data, 
                 aes(x = n_neurons, y = Accuracy * 100, color = Group),
                 fun = mean, geom = "line", size = 1.2) +
    
    # Labels and scales
    labs(x = "Number of neurons", y = y_label, title = plot_title) +
    scale_x_continuous(breaks = seq(0, 120, by = 40), limits = c(0, 120)) +
    scale_y_continuous(name = y_label, breaks = y_breaks, limits = y_limits) +
    scale_color_manual(values = c("Short" = "#3500FF", "Long" = "#00CAFF"), 
                       labels = c("Short" = expression("Short-" * tau), "Long" = expression("Long-" * tau))) +
    theme_custom() +
    theme(legend.position = c(0.97, 0.7),
          legend.justification = c("right", "bottom"),
          legend.title = element_blank(),
          legend.background = element_rect(fill = "transparent", color = NA),
          plot.title = element_text(hjust = 0.5)) +
    guides(color = guide_legend(override.aes = list(alpha = 1, size = 1.5))) + 
    
    # Significance markers
    geom_segment(data = sig_data[sig_data$Significance == "Significant", ],
                 aes(x = n_neurons, xend = n_neurons,
                     y = y_limits[2],
                     yend = y_limits[2] - (y_limits[2] - y_limits[1]) / 44),
                 color = marker_color, size = 1, inherit.aes = FALSE)
  
  # Add dashed line for theoretical chance
  if (!is.null(chance_level) && !is.null(chance_ci_data) && nrow(chance_ci_data) > 0) {
    x_start <- min(chance_ci_data$n_neurons, na.rm = TRUE)
    x_end   <- max(chance_ci_data$n_neurons, na.rm = TRUE)
    p <- p + geom_segment(
      aes(x = x_start, xend = x_end, y = chance_level, yend = chance_level),
      linetype = "dashed", color = "gray20", size = 0.5
    )
  }
  
  return(p)
}

