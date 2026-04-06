#' Plot Distributions of Fitted Model Parameters
#'
#' Creates faceted violin and box plots to compare the distributions of fitted
#' exponential decay parameters (a, b, c) between short- and long-tau neuron groups.
#' It includes statistical annotations for comparisons.
#'
#' @param data_list A list of decoding result objects (e.g., `list(SSC_excl, PSC_excl)`).
#' @param param The parameter to plot ("a", "b", or "c").
#' @param y_limits A numeric vector of length 2 for the y-axis limits.
#' @param y_ticks A numeric vector for y-axis tick locations.
#' @param signif_y_position The y-axis position for significance annotations.
#' @param selected_types A character vector of specific conditions to plot (e.g., c("Single transient")).
#' @param selected_annotations A character vector of conditions for which to show significance annotations.
#' @param facet A logical indicating whether to facet the plot by condition.
#' @param remove_y_title A logical indicating whether to remove the y-axis title.
#' @param remove_signif A logical indicating whether to remove significance annotations.
#' @param remove_x_ticks A logical indicating whether to remove x-axis ticks and labels.
#' @param signif_vjust The vertical justification for the significance text.
#' @param offset A numeric value to adjust the vertical position of 'ns' labels.
#' @param scatter_size The size of the jittered data points.
#' @param scatter_alpha The transparency of the jittered data points.
#' @seealso `remove_outliers()` which is used by this function.
#' @return A ggplot object.

plot_parameter_distributions <- function(data_list, param, y_limits, y_ticks,
                                         signif_y_position = NULL,
                                         selected_types = NULL,
                                         selected_annotations = c("Single transient", "Single sustained", 
                                                                  "Popout transient", "Popout sustained"),
                                         facet = TRUE, remove_y_title = FALSE,
                                         remove_signif = FALSE, remove_x_ticks = FALSE,
                                         signif_vjust = 1.5, offset = 0.6,
                                         scatter_size = 2.5, scatter_alpha = 0.3) {
  
  period_stimuli <- list(
    list(period = "transient", stimuli_type = "ssc", label = "Single transient"),
    list(period = "sustained", stimuli_type = "ssc", label = "Single sustained"),
    list(period = "transient", stimuli_type = "psc", label = "Popout transient"),
    list(period = "sustained", stimuli_type = "psc", label = "Popout sustained")
  )
  
  combined_data_all <- data.frame()
  combined_data_no_outliers_all <- data.frame()
  signif_results <- list()
  summary_table <- data.frame()
  
  for (i in seq_along(period_stimuli)) {
    period <- period_stimuli[[i]]$period
    stimuli_type <- period_stimuli[[i]]$stimuli_type
    label <- period_stimuli[[i]]$label
    
    if (!is.null(selected_types) && !(label %in% selected_types)) {
      next
    }
    
    data_tmp <- data_list[[stimuli_type]][[period]]
    param_values_group1 <- data_tmp$group1_fit$parameters[, param]
    param_values_group2 <- data_tmp$group2_fit$parameters[, param]
    
    combined_data <- data.frame(
      Value = c(param_values_group1, param_values_group2),
      Group = factor(c(rep("Short-t", length(param_values_group1)),
                       rep("Long-t", length(param_values_group2))),
                     levels = c("Short-t", "Long-t")),
      Label = factor(label, levels = c("Single transient", "Single sustained", 
                                       "Popout transient", "Popout sustained"))
    )
    
    combined_data_all <- rbind(combined_data_all, combined_data)
    
    if (!remove_signif) {
      p_value <- wilcox.test(param_values_group1, param_values_group2)$p.value
      signif_text <- if (p_value < 0.001) "***" else if (p_value < 0.01) "**" else if (p_value < 0.05) "*" else "ns"
      adjusted_vjust <- if (signif_text == "ns") signif_vjust - offset else signif_vjust
      signif_results[[label]] <- list(p_value = p_value, signif_text = signif_text, signif_y_position = signif_y_position,
                                      signif_text_size = ifelse(p_value >= 0.05, 8, 16), adjusted_vjust = adjusted_vjust)
      
      summary_table <- rbind(summary_table, data.frame(
        Label = label,
        Median_Short_t = round(median(param_values_group1, na.rm = TRUE), 3),
        Median_Long_t = round(median(param_values_group2, na.rm = TRUE), 3),
        P_Value = round(p_value, 3),
        Significance = signif_text
      ))
    }
    
    combined_data_no_outliers <- combined_data %>%
      group_by(Group) %>%
      do(remove_outliers(., "Value"))
    
    combined_data_no_outliers_all <- rbind(combined_data_no_outliers_all, combined_data_no_outliers)
  }
  
  y_limits_calc <- if (is.null(y_limits)) range(combined_data_no_outliers_all$Value, na.rm = TRUE) else y_limits
  y_ticks_calc <- if (is.null(y_ticks)) pretty(y_limits_calc) else y_ticks
  
  if (is.null(signif_y_position)) {
    signif_y_position <- max(y_limits_calc)
  }
  
  y_label <- ifelse(param == "b", "Saturation rate",
                    ifelse(param == "c", "Asymptote value", paste("Parameter", toupper(param))))
  
  p <- ggplot(combined_data_no_outliers_all, aes(x = Group, y = Value, color = Group)) +
    geom_violin() +
    geom_boxplot(outlier.shape = NA, notch = FALSE, lwd = 0.7,
                 alpha = 0.5, width = 0.5, position = position_dodge(width = 0.75),
                 fatten = 0.9) +
    geom_jitter(width = 0.35, size = scatter_size, alpha = scatter_alpha, shape = 1, fill = NA) +
    labs(x = NULL, y = y_label) +
    scale_color_manual(values = c("Short-t" = "#3500FF", "Long-t" = "#00CAFF")) +
    scale_y_continuous(breaks = y_ticks_calc, limits = y_limits_calc) +
    theme_custom() +
    theme(legend.position = "none", axis.title.x = element_blank(),
          strip.background = element_rect(fill = "white"))
  
  if (!remove_signif) {
    for (label in names(signif_results)) {
      if (label %in% selected_annotations) {
        p <- p + ggsignif::geom_signif(
          comparisons = list(c("Short-t", "Long-t")),
          data = subset(combined_data_no_outliers_all, Label == label),
          annotations = signif_results[[label]]$signif_text,
          y_position = signif_results[[label]]$signif_y_position,
          textsize = signif_results[[label]]$signif_text_size,
          vjust = signif_results[[label]]$adjusted_vjust,
          color = "black"
        )
      }
    }
  }
  
  if (remove_y_title) p <- p + theme(axis.title.y = element_blank())
  if (remove_x_ticks) p <- p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
  if (facet) p <- p + facet_wrap(~ Label, ncol = 4)
  
  print(summary_table)
  
  return(p)
}