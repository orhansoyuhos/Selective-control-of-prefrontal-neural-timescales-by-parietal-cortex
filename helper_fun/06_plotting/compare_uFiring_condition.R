#' Plot Overlaid Density Curves for Baseline Firing Rate
#'
#' Creates a plot with overlaid density curves to compare the distributions of
#' baseline firing rates between two conditions (e.g., control vs. inactivation).
#'
#' @param uFiring_control A numeric vector of firing rates for the control condition.
#' @param uFiring_inact A numeric vector of firing rates for the inactivation condition.
#' @param monkey A character string indicating the monkey ("Q", "J", or "JQ") to set plot colors and labels.
#' @param y_max (Optional) The maximum value for the y-axis.
#' @return A ggplot object.

compare_uFiring_condition <- function(uFiring_control, uFiring_inact, monkey = 'Q', y_max = NaN) {
  
  if (monkey == 'J') {
    color_palette_1 <- "#6c5ce7"
    color_palette_2 <- "#95a5a6"
    x_label <- paste("Baseline firing rate for monkey (Hz)", monkey)
  } else if (monkey == 'Q') {
    color_palette_1 <- "#fd79a8"
    color_palette_2 <- "#95a5a6"
    x_label <- paste("Baseline firing rate for monkey (Hz)", monkey)
  } else {
    color_palette_1 <- "#004BFF"
    color_palette_2 <- "#00FF35"
    x_label <- paste("Baseline firing rate (Hz)")
  }
  
  control_str <- paste0("Control", "\n(n = ", length(uFiring_control), ")")
  inact_str <- paste0("Inactivation", "\n(n = ", length(uFiring_inact), ")")
  
  data_long <- data.frame(value = c(uFiring_control, uFiring_inact),
                          group = c(rep(control_str, length(uFiring_inact)),
                                    rep(inact_str, length(uFiring_control))))
  
  labels <- c(control_str, inact_str)
  colorPalette <- c(color_palette_1, color_palette_2)
  names(colorPalette) <- labels
  
  f_hist <- ggplot(data_long, aes(x=value)) +
    geom_density(aes(color=group), size=2.5, alpha=0.8) +
    scale_color_manual(values = colorPalette) +
    labs(x=x_label, y="Probability density") +
    theme_custom() +
    theme(
      legend.position = c(0.82, 0.85),
      legend.title = element_blank(),
      legend.key.height = unit(1.6, 'cm')
    )
  
  if (!is.na(y_max) && !is.nan(y_max)) {
    f_hist <- f_hist +
      scale_y_continuous(breaks = c(0, y_max), limits = c(0, y_max))
  }
  
  return(f_hist)
}