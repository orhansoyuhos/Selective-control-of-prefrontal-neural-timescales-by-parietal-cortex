#' Generate a Comparative Coefficient Plot
#'
#' Creates a coefficient plot to compare the estimates and confidence intervals
#' from two regression models (e.g., control vs. inactivation).
#'
#' @param MODEL1 The first fitted model object (e.g., from `rlm`).
#' @param MODEL2 The second fitted model object.
#' @param labels A character vector of length 2 to label the two models.
#' @return A ggplot object showing the comparative coefficient plot.

generate_comparison_ci_plot <- function(MODEL1, MODEL2, labels = c("Control", "Inactivation")) {
  tidy_model1 <- broom::tidy(MODEL1, conf.int = TRUE)
  tidy_model2 <- broom::tidy(MODEL2, conf.int = TRUE)
  
  tidy_model1$State <- labels[1]
  tidy_model2$State <- labels[2]
  
  combined_data <- rbind(tidy_model1, tidy_model2)
  
  combined_data <- combined_data[combined_data$term != "(Intercept)" & combined_data$term != "uFiring", ]
  
  combined_data$term <- factor(combined_data$term,
                               levels = rev(c("single_transient", "single_sustained",
                                              "popout_transient", "popout_sustained")),
                               labels = rev(c("Single transient", "Single sustained",
                                              "Popout transient", "Popout sustained")))
  
  combined_data <- combined_data[order(combined_data$term, decreasing = TRUE), ]
  
  max_val <- 120
  min_val <- -120
  
  inactivation_colors <- rev(c("#CA345D", "#A9CA34", "#34CAA1", "#FF6347"))
  control_colors <- rev(c("#D55C7D", "#BAD55C", "#5CD5B4", "#FF7F50"))
  
  dodge_width <- 0.8
  
  comparison_plot <- ggplot(combined_data, aes(x = term, y = estimate,
                                               ymin = conf.low, ymax = conf.high,
                                               group = interaction(term, State))) +
    geom_hline(aes(yintercept = 0), linetype = "dashed", color = "gray20", size = 0.8) +
    geom_point(aes(shape = State, color = interaction(term, State)),
               position = position_dodge(width = dodge_width), size = 8, alpha = 1) +
    geom_linerange(aes(color = interaction(term, State), linetype = State),
                   position = position_dodge(width = dodge_width), size = 1.5) +
    geom_label(aes(label = round(estimate, 2)),
               position = position_dodge(width = dodge_width),
               vjust = -0.5, size = 6,
               label.padding = unit(0.2, "lines"),
               label.size = 0,
               color = "black", fill = alpha("white", 0.8)) +
    scale_shape_manual(values = c(Control = 16, Inactivation = 18)) +
    scale_color_manual(values = c(
      setNames(control_colors, paste(levels(combined_data$term), labels[1], sep=".")),
      setNames(inactivation_colors, paste(levels(combined_data$term), labels[2], sep="."))
    )) +
    scale_linetype_manual(values = c(Control = "dashed", Inactivation = "solid")) +
    coord_flip(ylim = c(min_val, max_val)) +
    scale_y_continuous(breaks = c(0, min_val, max_val)) +
    labs(y = "CI of coefficients", x = NULL) +
    theme_custom() +
    theme(
      axis.ticks.y = element_blank(),
      axis.text.y = element_text(),
      legend.title = element_blank(),
      legend.position = "none"
    )
  
  return(comparison_plot)
}