#' Plot and Compare Neuron-Dropping Curves Between Conditions for One Group (REVISED)
#'
#' For a single neuron group, this function plots and compares the neuron-dropping
#' curves from control and inactivation conditions. It now correctly handles
#' different neuron count steps and potential mismatches in data length.
#'
#' @param data_control_df A processed data frame of control condition results (must include 'n_neurons' column).
#' @param data_inactivation_df A processed data frame of inactivation condition results.
#' @param stimuli_type The stimulus type ("Single" or "Popout").
#' @param period The analysis period ("transient" or "sustained").
#' @param y_label The label for the primary y-axis.
#' @param y_breaks A numeric vector for primary y-axis ticks.
#' @param y_limits A numeric vector for primary y-axis limits.
#' @param y2_label The label for the secondary y-axis.
#' @param y2_breaks A numeric vector for secondary y-axis ticks.
#' @param y2_limits A numeric vector for secondary y-axis limits.
#' @param group_label A string identifying the neuron group ("short" or "long").
#' @param significance_color The color for significance markers.
#' @return A list containing the ggplot object (`plot`) and the difference data (`diff_data`).

plot_discriminability_change <- function(data_control_df, data_inactivation_df,
                                         stimuli_type, period,
                                         y_label, y_breaks, y_limits,
                                         y2_label, y2_breaks, y2_limits,
                                         group_label,
                                         significance_color = "gray40") {
  
  common_neurons <- intersect(data_control_df$n_neurons, data_inactivation_df$n_neurons)
  
  data_control_df <- data_control_df[data_control_df$n_neurons %in% common_neurons, ]
  data_inactivation_df <- data_inactivation_df[data_inactivation_df$n_neurons %in% common_neurons, ]
  
  # Helper function to summarize data
  prepare_data <- function(df, condition_label) {
    neuron_counts <- df$n_neurons
    iteration_data <- df[, setdiff(names(df), "n_neurons")]
    
    means <- rowMeans(iteration_data, na.rm = TRUE) * 100
    se <- apply(iteration_data, 1, function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))) * 100
    ci <- 1.96 * se
    
    data_frame <- data.frame(Neuron = neuron_counts, Value = means, CI = ci, Group = condition_label)
    data_frame$Lower <- data_frame$Value - data_frame$CI
    data_frame$Upper <- data_frame$Value + data_frame$CI
    data_frame$Group <- factor(data_frame$Group, levels = c("Control", "Inactivation"))
    return(data_frame)
  }
  
  data_control_prepared <- prepare_data(data_control_df, "Control")
  data_inactivation_prepared <- prepare_data(data_inactivation_df, "Inactivation")
  all_data <- rbind(data_control_prepared, data_inactivation_prepared)
  
  # Define components for relative change and its CI
  diff_val <- data_inactivation_prepared$Value - data_control_prepared$Value
  control_val <- data_control_prepared$Value
  relative_change_val <- ifelse(control_val == 0, 
                                0, 
                                (diff_val / control_val) * 100)
  ci_diff <- sqrt(data_inactivation_prepared$CI^2 + data_control_prepared$CI^2)
  ci_control <- data_control_prepared$CI
  relative_change_ci <- ifelse(diff_val == 0 | control_val == 0,
                               0,
                               abs(relative_change_val) * sqrt((ci_diff / diff_val)^2 + (ci_control / control_val)^2))
  diff_data <- data.frame(
    Neuron = data_control_prepared$Neuron,
    Value = relative_change_val,
    CI = relative_change_ci
  )
  
  diff_data$Lower <- diff_data$Value - diff_data$CI
  diff_data$Upper <- diff_data$Value + diff_data$CI
  diff_data$Group <- "Difference"
  
  control_matrix <- as.matrix(data_control_df[, -1])
  inactivation_matrix <- as.matrix(data_inactivation_df[, -1])
  
  wilcox_tests <- sapply(1:nrow(control_matrix), function(i) {
    tryCatch({
      wilcox.test(control_matrix[i, ], inactivation_matrix[i, ])$p.value
    }, error = function(e) NA)
  })
  
  p_adjusted <- p.adjust(wilcox_tests, method = "BH")
  significance <- ifelse(p_adjusted < 0.05, "Significant", "Not Significant")
  sig_data <- data.frame(Neuron = data_control_prepared$Neuron, Significance = significance)
  
  inactivation_color <- if (group_label == "short") "#3500FF" else "#00CAFF"
  control_color <- "#808080"
  
  tw_color <- if (stimuli_type == "Single" && period == "transient") "#D55C7D"
  else if (stimuli_type == "Single" && period == "sustained") "#BAD55C"
  else if (stimuli_type == "Popout" && period == "transient") "#5CD5B4"
  else if (stimuli_type == "Popout" && period == "sustained") "#FF7F50"
  
  coeff <- diff(y_limits) / diff(y2_limits)
  
  p <- ggplot() +
    geom_ribbon(data = all_data, aes(x = Neuron, ymin = Lower, ymax = Upper, fill = Group), alpha = 0.3) +
    geom_line(data = all_data, aes(x = Neuron, y = Value, color = Group), size = 1, alpha = 0.9) +
    geom_ribbon(data = diff_data, aes(x = Neuron, ymin = (Lower - y2_limits[1]) * coeff + y_limits[1], ymax = (Upper - y2_limits[1]) * coeff + y_limits[1]), fill = tw_color, alpha = 0.3) +
    geom_line(data = diff_data, aes(x = Neuron, y = (Value - y2_limits[1]) * coeff + y_limits[1]), color = tw_color, size = 1.2) +
    labs(x = "Number of neurons", y = y_label) +
    scale_x_continuous(breaks = seq(0, 120, by = 40), limits=c(0, 120)) + 
    scale_y_continuous(name = y_label, breaks = y_breaks,
                       sec.axis = sec_axis(~ (. - y_limits[1]) / coeff + y2_limits[1], name = y2_label, breaks = y2_breaks)) +
    coord_cartesian(ylim = y_limits) +
    
    scale_color_manual(values = c("Control" = control_color, "Inactivation" = inactivation_color)) +
    scale_fill_manual(values = c("Control" = control_color, "Inactivation" = inactivation_color)) +
    geom_hline(yintercept = (0 - y2_limits[1]) * coeff + y_limits[1], linetype = "dashed", color = "black") +
    theme_custom() +
    theme(legend.position = "bottom", legend.title = element_blank(), legend.background = element_rect(fill = "transparent", color = NA)) +
    geom_segment(data = subset(sig_data, Significance == "Significant"),
                 aes(x = Neuron, xend = Neuron, y = y_limits[1], yend = y_limits[1] + (y_limits[2] - y_limits[1]) / 44),
                 color = significance_color, size = 0.5, inherit.aes = FALSE)
  
  return(list(plot = p, diff_data = diff_data))
}