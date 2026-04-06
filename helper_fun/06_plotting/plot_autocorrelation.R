#' Plot and Compare Mean Autocorrelation Curves for Independent Groups
#'
#' Calculates and plots the mean autocorrelation curves with standard error
#' ribbons for two groups of neurons (e.g., short-tau vs. long-tau).
#'
#' @param ac_tau_lower A data frame of autocorrelation values for the first group.
#' @param ac_tau_higher A data frame of autocorrelation values for the second group.
#' @param time_points A numeric vector of time points corresponding to the columns of the ac data frames.
#' @return A ggplot object showing the two mean autocorrelation curves.

plot_autocorrelation <- function(ac_tau_lower, ac_tau_higher, time_points) {
  
  avg_se_lower <- data.frame(
    time_point = time_points[-1],
    mean = colMeans(ac_tau_lower[,-1], na.rm = TRUE),
    se = apply(ac_tau_lower[,-1], 2, function(x) sd(x, na.rm = TRUE) / sqrt(length(x)))
  )
  
  avg_se_higher <- data.frame(
    time_point = time_points[-1],
    mean = colMeans(ac_tau_higher[,-1], na.rm = TRUE),
    se = apply(ac_tau_higher[,-1], 2, function(x) sd(x, na.rm = TRUE) / sqrt(length(x)))
  )
  
  shorter_str_text <- paste0("Short-tau (n = ", nrow(ac_tau_lower), ")")
  longer_str_text  <- paste0("Long-tau (n = ", nrow(ac_tau_higher), ")")
  
  avg_se_lower$condition <- shorter_str_text
  avg_se_higher$condition <- longer_str_text
  
  combined_data <- rbind(avg_se_lower, avg_se_higher)
  combined_data$condition <- factor(
    combined_data$condition,
    levels = c(shorter_str_text, longer_str_text)
  )
  
  shorter_str_expr <- eval(bquote("Short-" * tau ~ "(n = " * .(nrow(ac_tau_lower)) * ")"))
  longer_str_expr  <- eval(bquote("Long-"  * tau ~ "(n = " * .(nrow(ac_tau_higher)) * ")"))
  
  labels       <- c(shorter_str_text, longer_str_text)
  tau_palette  <- c("#3500FF", "#00CAFF")
  names(tau_palette) <- labels
  
  figure_au <- ggplot(combined_data, aes(x = time_point, y = mean, color = condition)) +
    geom_line(size = 2) +
    geom_ribbon(aes(ymin = mean - se, ymax = mean + se, fill = condition), alpha = 0.3) +
    scale_color_manual(
      values = tau_palette,
      labels = c(shorter_str_expr, longer_str_expr),
      guide = guide_legend(title = NULL)
    ) +
    scale_fill_manual(
      values = tau_palette,
      labels = c(shorter_str_expr, longer_str_expr),
      guide = guide_legend(title = NULL)
    ) +
    labs(
      x = "Time lag (ms)",
      y = "Autocorrelation value"
    ) +
    theme_custom() +
    theme(
      legend.position = c(0.75, 0.92),
      legend.key.height = unit(1.2, "cm")
    ) +
    coord_cartesian(ylim = c(NA, 0.1)) +
    scale_x_continuous(
      breaks = c(-300, -200, -100, 0),
      labels = c("0", "100", "200", "300")
    ) +
    scale_y_continuous(breaks = c(0, 0.05, 0.1))
  
  return(figure_au)
}