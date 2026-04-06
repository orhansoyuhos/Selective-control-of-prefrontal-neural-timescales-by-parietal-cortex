#' Create a Sorted "Dumbbell" Plot for Paired Data
#'
#' Generates a plot showing the change in a parameter (e.g., tau) from a
#' control to an inactivation condition for each neuron. Neurons are sorted by
#' their control value and faceted by group (e.g., short- vs. long-tau).
#'
#' @param control A numeric vector of values for the control condition.
#' @param inact A numeric vector of values for the inactivation condition.
#' @param tau_control A numeric vector of control tau values used for grouping.
#' @param threshold The tau value used to split neurons into short/long groups.
#' @param parameter_name A string for the y-axis label (can use plotmath expressions).
#' @param y_limits (Optional) A numeric vector for y-axis limits.
#' @param y_ticks (Optional) A numeric vector for y-axis tick locations.
#' @return A ggplot object.

compare_sorted_tau <- function(control, inact, tau_control, threshold = NULL, parameter_name = "tau",
                           y_limits = NULL, y_ticks = NULL) {
  
  combined_data <- data.frame(
    control = control,
    inact = inact,
    tau_control = tau_control
  )
  
  combined_data <- combined_data[order(combined_data$control), ]
  combined_data$global_index <- seq_along(combined_data$control)
  
  if (!is.null(threshold)) {
    shorter_group_c <- which(combined_data$tau_control < threshold)
    longer_group_c <- which(combined_data$tau_control >= threshold)
    
    combined_data$group <- ifelse(combined_data$global_index %in% shorter_group_c,
                                  "Short~tau~neurons", "Long~tau~neurons")
    combined_data$group <- factor(combined_data$group,
                                  levels = c("Short~tau~neurons", "Long~tau~neurons"))
  } else {
    combined_data$group <- "All~neurons"
    combined_data$group <- factor(combined_data$group, levels = c("All~neurons"))
    shorter_group_c <- 1:nrow(combined_data) # Treat all as one group
    longer_group_c <- c()
  }
  
  combined_data$x_adjusted <- NA
  combined_data$x_adjusted[shorter_group_c] <- seq_along(shorter_group_c)
  if(length(longer_group_c) > 0) {
    combined_data$x_adjusted[longer_group_c] <- seq_along(longer_group_c) + length(shorter_group_c)
  }
  
  f_comparison <- ggplot(combined_data, aes(x = x_adjusted)) +
    geom_segment(aes(x = x_adjusted, xend = x_adjusted, y = control, yend = inact), color = "gray85") +
    geom_point(aes(y = control, color = "Control"), shape = 16, size = 4.5, alpha = 0.7) +
    geom_point(aes(y = inact, color = "Inactivation"), shape = 18, size = 5, alpha = 0.8) +
    scale_color_manual(values = c("Control" = "#004BFF", "Inactivation" = "#00FF35")) +
    labs(
      x = "Neurons",
      y = parameter_name,
      color = NULL
    ) +
    theme_custom() +
    theme(
      legend.position = c(0.92, 0.1),
      strip.background = element_rect(fill = "white")
    ) +
    facet_wrap(~group, scales = "free_x", nrow = 1, labeller = label_parsed)
  
  if (!is.null(y_limits) & !is.null(y_ticks)) {
    f_comparison <- f_comparison + scale_y_continuous(limits = y_limits, breaks = y_ticks)
  } else if (!is.null(y_limits)) {
    f_comparison <- f_comparison + scale_y_continuous(limits = y_limits)
  } else if (!is.null(y_ticks)) {
    f_comparison <- f_comparison + scale_y_continuous(breaks = y_ticks)
  }
  
  return(f_comparison)
}