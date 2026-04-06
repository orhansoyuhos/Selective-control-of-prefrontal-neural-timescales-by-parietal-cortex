#' Create a Scatter Plot for Paired Tau Data
#'
#' Generates a scatter plot to compare intrinsic timescale (tau) values from two
#' paired conditions (e.g., control vs. inactivation) on a log-log scale.
#'
#' @param tau_control A numeric vector of tau values for the control condition.
#' @param tau_inact A numeric vector of tau values for the inactivation condition.
#' @param which_monkey A logical vector indicating the monkey for each neuron.
#' @param monkey A character string to filter data by monkey ("Q", "J", or "JQ" for both).
#' @param add_fit_line A logical indicating whether to add a linear model fit line.
#' @return A ggplot object showing the paired comparison.

compare_tau_paired <- function(tau_control, tau_inact, which_monkey,
                               monkey, add_fit_line = FALSE, legend_pos = c(0.185, 1)) {
  
  combined_tau <- data.frame(
    tau_inact     = tau_inact,
    tau_control   = tau_control,
    monkey_category = which_monkey
  )
  
  if (monkey == "Q") {
    combined_tau <- combined_tau[combined_tau$monkey_category == "Q", ]
  } else if (monkey == "J") {
    combined_tau <- combined_tau[combined_tau$monkey_category == "J", ]
  }
  
  result_paired <- calculate_wilcoxon_effectSize_twoSample(
    combined_tau$tau_inact,
    combined_tau$tau_control,
    paired = TRUE
  )
  p_value <- result_paired$p_value
  
  combined_tau$tau_inact_log   <- log10(combined_tau$tau_inact)
  combined_tau$tau_control_log <- log10(combined_tau$tau_control)
  
  max_value <- max(max(combined_tau$tau_inact_log), max(combined_tau$tau_control_log))
  min_value <- min(min(combined_tau$tau_inact_log), min(combined_tau$tau_control_log))
  
  combined_tau$monkey_category <- factor(
    combined_tau$monkey_category,
    levels = c("J", "Q")
  )
  
  combined_tau <- combined_tau[order(combined_tau$monkey_category), ]
  
  if (monkey == "J") {
    new_palette   <- c("J"  = "#112A46")
    monkey_labels <- c("Monkey J")
  } else if (monkey == "Q") {
    new_palette   <- c("Q" = "#fd79a8")
    monkey_labels <- c("Monkey Q")
  } else if (monkey == "JQ") {
    new_palette   <- c("J"  = "#112A46", "Q" = "#fd79a8")
    monkey_labels <- c("Monkey J", "Monkey Q")
  }
  
  f_scatter <- ggplot(combined_tau, aes(x = tau_control_log, y = tau_inact_log, color = as.factor(monkey_category))) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "gray20", size = 1) +
    geom_point(size = 6, alpha = 0.5) +
    scale_color_manual(values = new_palette, name = NULL, labels = monkey_labels) +
    coord_cartesian(xlim = c(0, 2.5), ylim = c(0, 2.5)) +
    scale_x_continuous(breaks = seq(floor(min_value), 2.8, by = 0.5)) +
    scale_y_continuous(breaks = seq(floor(min_value), 2.8, by = 0.5)) +
    labs(
      x = expression(Log(tau[control])),
      y = expression(Log(tau[inactivation]))
    ) +
    theme_custom() +
    theme(
      legend.position = legend_pos,
      legend.box.background = element_rect(color = "black", size = 0.5)
    )
  
  if (add_fit_line) {
    f_scatter <- f_scatter +
      geom_smooth(method = "lm", color = "gray20", se = FALSE)
  }
  
  if (p_value == 0) {
    p_label <- "italic(p) < 1e-300"
  } else {
    p_exp   <- floor(log10(p_value))
    p_mant  <- p_value / 10^p_exp
    p_label <- paste0("italic(p) == ", round(p_mant, 2), " %*% 10^", p_exp)
  }
  
  f_scatter <- f_scatter +
    annotate("text", x = 2.6, y = -0.1, label = p_label, parse = TRUE, size  = 8, hjust = 1, vjust = 0)
  
  return(f_scatter)
}