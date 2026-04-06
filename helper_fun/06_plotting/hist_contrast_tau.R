#' Plot Overlaid Density Curves for Tau
#'
#' Creates a plot with overlaid density curves to compare the distributions of
#' intrinsic timescale (tau) values between two conditions (e.g., control vs. inactivation).
#'
#' @param tau_control A numeric vector of tau values for the control condition.
#' @param tau_inact A numeric vector of tau values for the inactivation condition.
#' @param threshold_value (Optional) A numeric value to draw a vertical line indicating a threshold.
#' @param monkey A character string indicating the monkey ("Q", "J", or "JQ") to set plot colors and labels.
#' @param y_max (Optional) The maximum value for the y-axis.
#' @return A ggplot object.

hist_contrast_tau <- function(tau_control, tau_inact,
                              threshold_value = NULL, 
                              monkey = 'Q', 
                              y_max = NaN,
                              legend_pos = c(0.82, 0.85)) {
  
  if (monkey == 'J') {
    color_palette_1 <-"#112A46" # older "#6c5ce7"
    color_palette_2 <- "#95a5a6"
    x_label <- expression(paste(tau, " values for monkey J"))
  } else if (monkey == 'Q') {
    color_palette_1 <- "#fd79a8"
    color_palette_2 <- "#95a5a6"
    x_label <- expression(paste(tau, " values for monkey Q"))
  } else {
    color_palette_1 <- "#004BFF"
    color_palette_2 <- "#00FF35"
    x_label <- expression(paste(tau, " values for two monkeys"))
  }
  
  control_str <- paste0("Control", "\n(n = ", length(tau_control), ")")
  inact_str <- paste0("Inactivation", "\n(n = ", length(tau_inact), ")")
  
  data_long <- data.frame(value = c(tau_control, tau_inact),
                          group = c(rep(control_str, length(tau_inact)),
                                    rep(inact_str, length(tau_control))))
  
  labels <- c(control_str, inact_str)
  colorPalette <- c(color_palette_1, color_palette_2)
  names(colorPalette) <- labels
  
  f_hist <- ggplot(data_long, aes(x=value)) +
    geom_density(aes(color=group), size=2.5, alpha=0.8) +
    scale_color_manual(values = colorPalette) +
    labs(x=x_label, y="Probability density") +
    theme_custom() +
    theme(
      legend.position = legend_pos,
      legend.title = element_blank(),
      legend.key.height = unit(1.6, 'cm')
    )
  
  if (!is.null(threshold_value)) {
    f_hist <- f_hist + geom_vline(aes(xintercept=threshold_value), color="black",
                                  linetype="dashed", size = 1.5)
  }
  
  if (!is.na(y_max) && !is.nan(y_max)) {
    f_hist <- f_hist +
      scale_y_continuous(breaks = c(0, y_max), limits = c(0, y_max))
  }
  
  return(f_hist)
}