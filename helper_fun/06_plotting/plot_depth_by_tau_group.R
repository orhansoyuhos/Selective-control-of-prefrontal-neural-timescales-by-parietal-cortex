#' Plot Recording Depth Comparison Between Tau Groups (Box Plot)
#'
#' @description
#' Creates a box plot to compare the distribution of recording depths
#' between short-tau and long-tau neuron groups.
#'
#' @param df The data frame containing neuron data. Must include columns
#'   'depth_um' and 'tau_group'. Can optionally include 'monkey'.
#' @param monkey A character string for filtering by monkey: "JQ" (both), "J",
#'   or "Q". Defaults to "JQ".
#' @param show_jitter A logical value. If TRUE, shows individual data points.
#'   Defaults to TRUE.
#' @param y_limits A numeric vector of two values for the y-axis range
#'   (e.g., c(0, 2500)). If NULL (default), the range is determined automatically.
#'
#' @return A ggplot object showing the depth comparison. Also prints
#'   statistical results to the console.
#' @details This function requires the 'ggsignif' library for significance bars.
#'   Run `install.packages("ggsignif")` if you don't have it.

plot_depth_by_tau_group <- function(df, monkey = "JQ", show_jitter = TRUE, y_limits = NULL) {
  
  # --- 1. Filter data by monkey ---
  if (monkey == "Q") {
    df <- df[df$monkey == "Q", ]
  } else if (monkey == "J") {
    df <- df[df$monkey == "J", ]
  }
  
  # --- 2. Prepare data for plotting ---
  # Ensure tau_group is a factor with the correct order
  df$tau_group <- factor(df$tau_group, levels = c("short-t", "long-t"))
  
  # Extract groups for statistical testing
  group_short <- df[df$tau_group == "short-t", ]$depth_um
  group_long  <- df[df$tau_group == "long-t", ]$depth_um
  
  # --- 3. Perform statistical test ---
  # Using a two-sample Wilcoxon test (Mann-Whitney U)
  result_unpaired <- wilcox.test(group_short, group_long, paired = FALSE)
  cat("--- Wilcoxon Test: Depth of Short-tau vs. Long-tau ---\n")
  print(result_unpaired)
  
  # --- 4. Create the plot ---
  # Define labels and styling elements
  x_labels_plotmath <- c(
    "short-t" = expression(paste("Short-", tau)),
    "long-t"  = expression(paste("Long-", tau))
  )
  
  # Helper function for significance annotations
  significance_label <- function(p_value) {
    if (p_value < 0.001) "***" else if (p_value < 0.01) "**" else if (p_value < 0.05) "*" else "ns"
  }
  significance_size <- function(p_value) {
    if (p_value >= 0.05) 8 else 16 # Larger size for significant results
  }
  
  # Determine y-position for the significance bar
  max_value <- max(df$depth_um, na.rm = TRUE)
  signif_y_position <- max_value * 1
  
  # Define the custom breaks for the y-axis
  y_axis_breaks <- c(0, 600, 1200, 1800, 2400)
  
  p <- ggplot(df, aes(x = tau_group, y = depth_um, color = tau_group, fill = tau_group))
  
  # Add jitter points if requested
  if (show_jitter) {
    p <- p + geom_jitter(
      width = 0.25,
      size = 3.5,
      alpha = 0.3,
      shape = 16 
    )
  }
  
  p <- p + geom_boxplot(
    outlier.shape = NA, 
    notch = FALSE,
    lwd = 1.2,
    alpha = 0.4, 
    width = 0.5
  ) +
    labs(x = NULL, y = "Recording depth (µm)") +
    scale_color_manual(values = c("short-t" = "#3500FF", "long-t" = "#00CAFF")) +
    scale_fill_manual(values = c("short-t" = "#3500FF", "long-t" = "#00CAFF")) +
    scale_x_discrete(labels = x_labels_plotmath) +
    scale_y_continuous(breaks = y_axis_breaks, limits = y_limits) +
    theme_custom() +
    theme(legend.position = "none") +
    geom_signif(
      comparisons = list(c("short-t", "long-t")),
      annotations = significance_label(result_unpaired$p.value),
      y_position = signif_y_position,
      textsize = significance_size(result_unpaired$p.value),
      vjust = 0.5, # Adjust vertical position of the label
      color = "black"
    )
  
  return(p)
}
