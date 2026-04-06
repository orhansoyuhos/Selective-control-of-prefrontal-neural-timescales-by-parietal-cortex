#' Analyze and Plot Area Under Curve (AUC) Results
#'
#' Compares AUC values between short- and long-tau neuron groups across different
#' experimental conditions. It performs statistical tests and generates a composite
#' plot summarizing the results.
#'
#' @param SSC_data_c Control data for single-stimulus conditions.
#' @param PSC_data_c Control data for popout-stimulus conditions.
#' @param SSC_data_i (Optional) Inactivation data for single-stimulus conditions.
#' @param PSC_data_i (Optional) Inactivation data for popout-stimulus conditions.
#' @param seed_n A random seed for reproducibility in AUC calculations.
#' @param y_limits A numeric vector of length 2 for the y-axis limits.
#' @param y_ticks A numeric vector for y-axis tick locations.
#' @param y_position_significance A list of numeric vectors specifying the y-positions for significance bars.
#' @param offset A numeric value to adjust the vertical position of 'ns' labels.
#' @return A list containing the ggplot object (`plot_auc`) and two data frames
#'   with statistical results (`stats_short_vs_long`, `stats_vs_zero`).

analyze_auc <- function(SSC_data_c, PSC_data_c,
                        SSC_data_i = NULL, PSC_data_i = NULL,
                        y_limits = c(0.48, 1.05),
                        y_ticks = seq(0.5, 1, by = 0.1),
                        y_position_significance = list(
                          c(1.01, 1.01, 1.04),
                          c(1.01, 1.01, 1.04),
                          c(1.01, 1.01, 1.04),
                          c(1.01, 1.01, 1.04)
                        ),
                        offset = 0.7,
                        seed_n) {
  
  stats_short_vs_long <- data.frame(
    condition = character(), p_value = numeric(),
    effect_size = numeric(), mean_short = numeric(),
    mean_long = numeric(), median_short = numeric(),
    median_long = numeric(), stringsAsFactors = FALSE
  )
  
  stats_vs_zero <- data.frame(
    condition = character(), duration = character(),
    p_value = numeric(), effect_size = numeric(),
    mean_value = numeric(), median_value = numeric(),
    stringsAsFactors = FALSE
  )
  
  annotation_data <- data.frame(
    condition = character(),
    label = character(),
    y_position = numeric(),
    x_start = numeric(),
    x_end = numeric(),
    size = numeric(),
    vjust = numeric(),
    test_type = character(),
    stringsAsFactors = FALSE
  )
  
  significance_label <- function(p_value) {
    if (p_value < 0.001) "***" else if (p_value < 0.01) "**" else if (p_value < 0.05) "*" else "ns"
  }
  significance_size <- function(p_value) {
    if (p_value >= 0.05) 8 else 16
  }
  vjust_adjustment <- function(signif_text, offset) {
    if (signif_text == "ns") 0.5 - offset else 0.5
  }
  
  period_stimuli_combinations <- list(
    list(period = "transient", stimuli_type = "single", label = "Single transient"),
    list(period = "sustained", stimuli_type = "single", label = "Single sustained"),
    list(period = "transient", stimuli_type = "popout", label = "Popout transient"),
    list(period = "sustained", stimuli_type = "popout", label = "Popout sustained")
  )
  
  data_all <- data.frame(value = numeric(0), condition = character(0), duration = character(0), stringsAsFactors = FALSE)
  
  is_inactivation <- !is.null(SSC_data_i) && !is.null(PSC_data_i)
  
  for (i in seq_along(period_stimuli_combinations)) {
    condition <- period_stimuli_combinations[[i]]$label
    period <- period_stimuli_combinations[[i]]$period
    stimuli_type <- period_stimuli_combinations[[i]]$stimuli_type
    
    if (stimuli_type == "single") {
      data_control <- SSC_data_c
      data_inactivation <- SSC_data_i
    } else if (stimuli_type == "popout") {
      data_control <- PSC_data_c
      data_inactivation <- PSC_data_i
    }
    
    auc_control_short <- calculate_AUCs_grouped(data_control,  stimuli_type, period, group = "short", seed_n = seed_n)$auc_values
    auc_control_long <- calculate_AUCs_grouped(data_control, stimuli_type, period, group = "long", seed_n = seed_n)$auc_values
    
    if (is_inactivation) {
      auc_inactivation_short <- calculate_AUCs_grouped(data_inactivation, stimuli_type, period, group = "short", seed_n = seed_n)$auc_values
      auc_inactivation_long <- calculate_AUCs_grouped(data_inactivation, stimuli_type, period, group = "long", seed_n = seed_n)$auc_values
      
      delta_short <- ((auc_inactivation_short - auc_control_short) / auc_control_short) * 100
      delta_long <- ((auc_inactivation_long - auc_control_long) / auc_control_long) * 100
      
      data <- data.frame(
        value = c(delta_short, delta_long),
        condition = rep(condition, length(delta_short) + length(delta_long)),
        duration = rep(c("Short-t", "Long-t"), each = length(delta_short)),
        stringsAsFactors = FALSE
      )
    } else {
      data <- data.frame(
        value = c(auc_control_short, auc_control_long),
        condition = rep(condition, length(auc_control_short) + length(auc_control_long)),
        duration = rep(c("Short-t", "Long-t"), each = length(auc_control_short)),
        stringsAsFactors = FALSE
      )
    }
    
    data_all <- rbind(data_all, data)
    
    result_short_vs_zero <- calculate_wilcoxon_effectSize_oneSample(data$value[data$duration == "Short-t"], mu = 0)
    result_long_vs_zero <- calculate_wilcoxon_effectSize_oneSample(data$value[data$duration == "Long-t"], mu = 0)
    result_short_vs_long <- calculate_wilcoxon_effectSize_twoSample(
      data$value[data$duration == "Short-t"], data$value[data$duration == "Long-t"], paired = FALSE
    )
    
    p_short_vs_zero <- result_short_vs_zero$p_value
    p_long_vs_zero <- result_long_vs_zero$p_value
    p_short_vs_long <- result_short_vs_long$p_value
    
    stats_short_vs_long <- rbind(stats_short_vs_long, data.frame(
      condition = condition, p_value = result_short_vs_long$p_value,
      effect_size = result_short_vs_long$effect_size, mean_short = mean(data$value[data$duration == "Short-t"]),
      mean_long = mean(data$value[data$duration == "Long-t"]), median_short = result_short_vs_long$median_group1,
      median_long = result_short_vs_long$median_group2, stringsAsFactors = FALSE
    ))
    
    stats_vs_zero <- rbind(stats_vs_zero, data.frame(
      condition = condition, duration = "Short-t", p_value = result_short_vs_zero$p_value,
      effect_size = result_short_vs_zero$effect_size, mean_value = mean(data$value[data$duration == "Short-t"]),
      median_value = result_short_vs_zero$median_group, stringsAsFactors = FALSE
    ))
    
    stats_vs_zero <- rbind(stats_vs_zero, data.frame(
      condition = condition, duration = "Long-t", p_value = result_long_vs_zero$p_value,
      effect_size = result_long_vs_zero$effect_size, mean_value = mean(data$value[data$duration == "Long-t"]),
      median_value = result_long_vs_zero$median_group, stringsAsFactors = FALSE
    ))
    
    tests <- list(
      list(p = p_short_vs_zero, x_start = 0.8, x_end = 1.2, test_type = "Short vs Zero"),
      list(p = p_long_vs_zero, x_start = 1.8, x_end = 2.2, test_type = "Long vs Zero"),
      list(p = p_short_vs_long, x_start = 1, x_end = 2, test_type = "Short vs Long")
    )
    
    for (j in 1:3) {
      test <- tests[[j]]
      signif_text <- significance_label(test$p)
      signif_size <- significance_size(test$p)
      y_pos <- y_position_significance[[i]][j]
      vjust <- vjust_adjustment(signif_text, offset)
      
      annotation_data <- rbind(annotation_data, data.frame(
        condition = condition, label = signif_text, y_position = y_pos,
        x_start = test$x_start, x_end = test$x_end, size = signif_size,
        vjust = vjust, test_type = test$test_type, stringsAsFactors = FALSE
      ))
    }
  }
  
  data_all <- data_all %>%
    mutate(
      condition = factor(condition, levels = c("Single transient", "Single sustained", "Popout transient", "Popout sustained")),
      duration = factor(duration, levels = c("Short-t", "Long-t"))
    )
  
  color_mapping <- c("Short-t" = "#3500FF", "Long-t" = "#00CAFF")
  diamond_colors <- c(
    "Single transient" = "#D55C7D",
    "Single sustained" = "#BAD55C",
    "Popout transient" = "#5CD5B4",
    "Popout sustained" = "#FF7F50"
  )
  
  annotation_data <- annotation_data %>%
    mutate(
      color = case_when(
        test_type == "Short vs Zero" ~ color_mapping["Short-t"],
        test_type == "Long vs Zero"  ~ color_mapping["Long-t"],
        TRUE                         ~ "black"
      )
    )
  
  plot_auc <- ggplot(data_all, aes(x = duration, y = value, color = duration)) +
    geom_quasirandom(dodge.width = 0.8, size = 5, alpha = 0.3) +
    stat_summary(aes(fill = condition), fun = median, geom = "point", shape = 23, size = 8, color = "gray20", position = position_dodge(width = 0.8)) +
    facet_grid(. ~ factor(condition)) +
    scale_color_manual(values = color_mapping) +
    scale_fill_manual(values = diamond_colors) +
    theme_custom() +
    theme(
      legend.position = "none",
      panel.spacing = unit(0.2, "lines"),
      strip.background = element_rect(fill = "white"),
      panel.border = element_blank()
      # ,
      # panel.background = element_rect(fill = "#F9F9F9", color = NA),
      # plot.background = element_rect(fill = "#F9F9F9", color = NA)
    ) +
    xlab("") +
    ylab(ifelse(is_inactivation, "Δ Area under curve (%)", "Normalized AUC")) +
    scale_y_continuous(limits = y_limits, breaks = y_ticks) +
    new_scale_color() +
    geom_segment(data = annotation_data, aes(x = x_start, xend = x_end, y = y_position, yend = y_position, color = color), inherit.aes = FALSE) +
    geom_text(data = annotation_data, aes(x = (x_start + x_end) / 2, y = y_position, label = label, size = size, vjust = vjust, color = color), inherit.aes = FALSE) +
    geom_segment(data = annotation_data, aes(x = x_start, xend = x_start, y = y_position, yend = y_position - 0.02 * diff(y_limits), color = color), inherit.aes = FALSE) +
    geom_segment(data = annotation_data, aes(x = x_end, xend = x_end, y = y_position, yend = y_position - 0.02 * diff(y_limits), color = color), inherit.aes = FALSE) +
    scale_color_identity() +
    scale_size_identity()
  
  return(list(plot_auc = plot_auc,
              stats_short_vs_long = stats_short_vs_long,
              stats_vs_zero = stats_vs_zero))
}