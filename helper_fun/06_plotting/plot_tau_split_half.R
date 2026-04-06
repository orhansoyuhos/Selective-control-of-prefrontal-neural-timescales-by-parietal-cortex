#' Create a Scatter Plot for Split-Half Tau Data
#'
#' Generates a scatter plot to compare intrinsic timescale (tau) values from the
#' first and second halves of a recording session on a log-log scale. This is
#' used to assess the stability of the timescale measurements.
#'
#' @param tau_group1 A numeric vector of tau values from the first group
#' @param tau_group2 A numeric vector of tau values from the second group
#' @param which_monkey A character or factor vector indicating the monkey for each neuron.
#' @param monkey A character string to filter data by monkey ("Q", "J", or "JQ" for both).
#' @param add_fit_line A logical indicating whether to add a linear model fit line.
#' @return A ggplot object showing the split-half comparison.

plot_tau_split_half <- function(tau_group1, tau_group2, 
                                group1_name, group2_name,
                                which_monkey, monkey, 
                                add_fit_line = FALSE) {
  
  # Create a data frame with the split-half data
  combined_tau <- data.frame(
    tau_half1       = tau_group1,
    tau_half2       = tau_group2,
    monkey_category = which_monkey
  )
  
  # Filter by monkey if specified
  if (monkey == "Q") {
    combined_tau <- combined_tau[combined_tau$monkey_category == "Q", ]
  } else if (monkey == "J") {
    combined_tau <- combined_tau[combined_tau$monkey_category == "J", ]
  }
  
  # Calculate Spearman correlation for the annotation
  corr_test <- cor.test(combined_tau$tau_half1, combined_tau$tau_half2, method = "spearman")
  print(corr_test)
  r_value <- corr_test$estimate
  p_value <- corr_test$p.value
  
  # Log-transform the data for plotting
  combined_tau$tau_half1_log <- log10(combined_tau$tau_half1)
  combined_tau$tau_half2_log <- log10(combined_tau$tau_half2)
  
  max_value <- max(c(combined_tau$tau_half1_log, combined_tau$tau_half2_log), na.rm = TRUE)
  min_value <- min(c(combined_tau$tau_half1_log, combined_tau$tau_half2_log), na.rm = TRUE)
  
  combined_tau$monkey_category <- factor(
    combined_tau$monkey_category,
    levels = c("J", "Q")
  )
  
  combined_tau <- combined_tau[order(combined_tau$monkey_category), ]
  
  # Set up color palettes and labels based on the monkey selection
  if (monkey == "J") {
    new_palette   <- c("J" = "#112A46")
    monkey_labels <- c("Monkey J")
  } else if (monkey == "Q") {
    new_palette   <- c("Q" = "#fd79a8")
    monkey_labels <- c("Monkey Q")
  } else if (monkey == "JQ") {
    new_palette   <- c("J" = "#112A46", "Q" = "#fd79a8")
    monkey_labels <- c("Monkey J", "Monkey Q")
  }
  
  # Create the scatter plot
  f_scatter <- ggplot(combined_tau, aes(x = tau_half1_log, y = tau_half2_log, color = as.factor(monkey_category))) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray20", linewidth = 1) +
    geom_point(size = 6, alpha = 0.6) +
    scale_color_manual(values = new_palette, name = NULL, labels = monkey_labels) +
    coord_cartesian(xlim = c(0, 2.5), ylim = c(0, 2.5)) +
    scale_x_continuous(breaks = seq(0, 2.5, by = 0.5)) +
    scale_y_continuous(breaks = seq(0, 2.5, by = 0.5)) +
    labs(
      x = bquote(Log(tau[.(group1_name)])),
      y = bquote(Log(tau[.(group2_name)]))
    ) +
    theme_custom() +
    theme(
      legend.position = c(0.185, 1),
      legend.box.background = element_rect(color = "black", size = 0.5)
    )
  
  # Add the linear model fit line if requested
  if (add_fit_line) {
    f_scatter <- f_scatter +
      geom_smooth(method = "lm", color = "gray20", se = FALSE)
  }
  
  rho_label <- paste0("italic(rho) == ", round(r_value, 2))
  
  if (p_value < 0.001) {
    p_value_text <- "italic(p) < .001"
  } else {
    p_value_text <- paste0("italic(p) == ", round(p_value, 3))
  }
  
  f_scatter <- f_scatter +
    annotate("text", x = 2.6, y = 0.2, label = rho_label, parse = TRUE, size = 8, hjust = 1, vjust = 0) +
    annotate("text", x = 2.6, y = -0.05, label = p_value_text, parse = TRUE, size = 8, hjust = 1, vjust = 0) +
    theme(plot.margin = unit(c(5.5, 20, 5.5, 5.5), "points")) # Adjust right margin
  
  return(f_scatter)
}