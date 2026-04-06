#' Plot the Difference Between Neuron Groups for the Control Condition (REVISED)
#'
#' This function calculates the difference in decoding accuracy between the "Short-tau"
#' and "Long-tau" groups for the control condition. It plots all four experimental
#' conditions (SSC/PSC x Transient/Sustained) as colored lines on a single figure.
#'
#' @param control_data The master list of PROCESSED control data.
#' @param trial_type_info A list containing stimulus labels for faceting.
#' @param y_label The label for the y-axis.
#' @param y_breaks A numeric vector for y-axis ticks.
#' @param y_limits A numeric vector for y-axis limits.
#' @return A ggplot object containing the combined difference plot.

plot_decoding_group_differences <- function(control_data, trial_type_info,
                                            y_label, y_breaks, y_limits) {
  
  # Helper to calculate stats (mean, CI) for a single group
  calc_stats <- function(df) {
    means <- rowMeans(df[, -1], na.rm = TRUE) * 100
    se <- apply(df[, -1], 1, function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x)))) * 100
    ci <- 1.96 * se
    data.frame(n_neurons = df$n_neurons, Mean = means, CI = ci)
  }
  
  plot_combinations <- list(
    list(stim = "ssc", prd = "transient"),
    list(stim = "ssc", prd = "sustained"),
    list(stim = "psc", prd = "transient"),
    list(stim = "psc", prd = "sustained")
  )
  
  all_diff_data <- list()
  
  for (combo in plot_combinations) {
    short_df <- control_data[[combo$stim]]$short$processed[[combo$prd]]
    long_df  <- control_data[[combo$stim]]$long$processed[[combo$prd]]
    
    common_neurons <- intersect(short_df$n_neurons, long_df$n_neurons)
    short_df <- short_df[short_df$n_neurons %in% common_neurons, ]
    long_df  <- long_df[long_df$n_neurons %in% common_neurons, ]
    
    short_stats <- calc_stats(short_df)
    long_stats  <- calc_stats(long_df)
    
    diff_df <- data.frame(
      n_neurons = short_stats$n_neurons,
      Value = short_stats$Mean - long_stats$Mean,
      CI = sqrt(short_stats$CI^2 + long_stats$CI^2)
    )
    diff_df$Lower <- diff_df$Value - diff_df$CI
    diff_df$Upper <- diff_df$Value + diff_df$CI
    
    # This column will now be used for color, not faceting
    diff_df$Condition <- paste(trial_type_info[[combo$stim]]$type, combo$prd)
    all_diff_data[[length(all_diff_data) + 1]] <- diff_df
  }
  
  final_plot_data <- do.call(rbind, all_diff_data)
  
  # Set factor levels for correct legend order
  condition_levels <- c("Single transient", "Single sustained", "Popout transient", "Popout sustained")
  final_plot_data$Condition <- factor(final_plot_data$Condition, levels = condition_levels)
  
  # Define colors for each condition
  condition_colors <- c(
    "Single transient" = "#D55C7D",
    "Single sustained" = "#BAD55C",
    "Popout transient" = "#5CD5B4",
    "Popout sustained" = "#FF7F50"
  )
  
  # --- PLOTTING ---
  p <- ggplot(final_plot_data, aes(x = n_neurons, y = Value, color = Condition, fill = Condition)) +
    geom_ribbon(aes(ymin = Lower, ymax = Upper), alpha = 0.2, linetype = 0) +
    geom_line(size = 1.2) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
    labs(x = "Number of neurons", y = y_label) +
    scale_x_continuous(breaks = seq(0, 120, by = 40), limits = c(0, 120)) +
    scale_y_continuous(breaks = y_breaks, limits = y_limits) +
    scale_color_manual(values = condition_colors) +
    scale_fill_manual(values = condition_colors) +
    guides(color = guide_legend(nrow = 2, byrow = TRUE)) + # Arrange legend in 2 rows
    theme_custom() +
    theme(
      legend.position = "top", # Move legend to the top
      legend.title = element_blank()
    )
  
  return(p)
}

