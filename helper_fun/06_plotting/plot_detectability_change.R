#' Plot and Compare Detectability Curves (Corrected)
#'
#' For a single neuron group, this function plots and compares the
#' neuron-dropping curves from the control and inactivation conditions.
#' This version is corrected to accept full data frames as input.
#'
#' @param data_control_df A data frame of control condition decoding results.
#' @param data_inactivation_df A data frame of inactivation condition decoding results.
#' @param stimuli_type The stimulus type ("single" or "popout").
#' @param period The analysis period ("transient" or "sustained").
#' @param y_label The label for the primary y-axis.
#' @param y_breaks A numeric vector for primary y-axis ticks.
#' @param y_limits A numeric vector for primary y-axis limits.
#' @param y2_label The label for the secondary y-axis.
#' @param y2_breaks A numeric vector for secondary y-axis ticks.
#' @param y2_limits A numeric vector for secondary y-axis limits.
#' @param group_label A string identifying the neuron group ("short" or "long").
#' @return A list containing the ggplot object and the difference data.

plot_detectability_change <- function(data_control_df, data_inactivation_df,
                                      stimuli_type, period,
                                      y_label, y_breaks, y_limits,
                                      y2_label, y2_breaks, y2_limits,
                                      group_label) {
  
  # Helper to prepare summarized data from a data frame
  prepare_data <- function(df, condition_label) {
    iteration_data <- df[, setdiff(names(df), "n_neurons")]
    means <- rowMeans(iteration_data, na.rm = TRUE) * 100
    se <- apply(iteration_data, 1, function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))) * 100
    ci <- 1.96 * se
    
    data_frame <- data.frame(Neuron = df$n_neurons, Value = means, CI = ci, Group = condition_label)
    data_frame$Lower <- data_frame$Value - data_frame$CI
    data_frame$Upper <- data_frame$Value + data_frame$CI
    data_frame$Group <- factor(data_frame$Group, levels = c("Control", "Inactivation"))
    return(data_frame)
  }
  
  # Find common neuron steps between control and inactivation
  common_neurons <- intersect(data_control_df$n_neurons, data_inactivation_df$n_neurons)
  data_control_df <- data_control_df[data_control_df$n_neurons %in% common_neurons, ]
  data_inactivation_df <- data_inactivation_df[data_inactivation_df$n_neurons %in% common_neurons, ]
  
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
  
  # Statistical test
  control_mat <- as.matrix(data_control_df[, -1])
  inactivation_mat <- as.matrix(data_inactivation_df[, -1])
  
  wilcox_tests <- sapply(1:nrow(control_mat), function(i) {
    tryCatch(wilcox.test(control_mat[i, ], inactivation_mat[i, ])$p.value, error = function(e) NA)
  })
  p_adjusted <- p.adjust(wilcox_tests, method = "BH")
  sig_data <- data.frame(Neuron = common_neurons, 
                         Significance = ifelse(!is.na(p_adjusted) & p_adjusted < 0.05, "Significant", "Not Significant"))
  
  inactivation_color <- if (group_label == "short") "#3500FF" else "#00CAFF"
  control_color <- "#808080"
  
  tw_color <- if (stimuli_type == "Single" && period == "transient") "#D55C7D"
  else if (stimuli_type == "Single" && period == "sustained") "#BAD55C"
  else if (stimuli_type == "Popout" && period == "transient") "#5CD5B4"
  else "#FF7F50"
  
  coeff <- diff(y_limits) / diff(y2_limits)
  
  p <- ggplot() +
    geom_ribbon(data = all_data, aes(x = Neuron, ymin = Lower, ymax = Upper, fill = Group), alpha = 0.3) +
    geom_line(data = all_data, aes(x = Neuron, y = Value, color = Group), size = 1, alpha = 0.9) +
    geom_ribbon(data = diff_data, aes(x = Neuron, ymin = (Lower - y2_limits[1]) * coeff + y_limits[1], ymax = (Upper - y2_limits[1]) * coeff + y_limits[1]), fill = tw_color, alpha = 0.3) +
    geom_line(data = diff_data, aes(x = Neuron, y = (Value - y2_limits[1]) * coeff + y_limits[1]), color = tw_color, size = 1.2) +
    labs(x = "Number of neurons", y = y_label) +
    scale_x_continuous(breaks = seq(0, 120, by = 40)) + 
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
                 color = "gray40", size = 0.5, inherit.aes = FALSE)
  
  return(list(plot = p, diff_data = diff_data))
}
