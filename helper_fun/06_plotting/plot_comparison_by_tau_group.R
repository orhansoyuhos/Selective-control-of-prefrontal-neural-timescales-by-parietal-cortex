#' Plot Comparison by Tau Group
#'
#' @description
#' Creates a box plot to compare a specified variable between tau groups.
#' Safely handles an optional y_limits parameter and adjusts annotation
#' position based on statistical significance.
#'
#' @param df The data frame. Must include the specified y_var and 'tau_group'.
#' @param y_var A character string specifying the column name for the y-axis.
#' @param y_label A character string for the y-axis label. Defaults to a formatted version of y_var.
#' @param monkey A character string for filtering: "JQ" (both), "J", or "Q".
#' @param show_jitter If TRUE, shows individual data points.
#' @param y_limits A numeric vector for the y-axis range. Can be NULL.
#' @param signif_positions A numeric vector of length 2 specifying the absolute
#'   y-coordinates for significant and non-significant annotations, respectively.
#'   If NULL (default), positions are calculated automatically.
#'
#' @return A ggplot object. Also prints statistical results to the console.
#' @import ggplot2
#' @import ggsignif
#' @importFrom tools toTitleCase

plot_comparison_by_tau_group <- function(df, y_var, y_label = NULL, monkey = "JQ", show_jitter = TRUE, y_limits = NULL, signif_positions = NULL) {
  
  if (!y_var %in% names(df)) {
    stop(paste("Column '", y_var, "' not found in the data frame.", sep = ""))
  }
  
  if (monkey == "Q") {
    df <- df[df$monkey == "Q", ]
  } else if (monkey == "J") {
    df <- df[df$monkey == "J", ]
  }
  
  df$tau_group <- factor(df$tau_group, levels = c("short-t", "long-t"))
  
  formula <- as.formula(paste(y_var, "~ tau_group"))
  result_unpaired <- wilcox.test(formula, data = df, exact = FALSE)
  
  cat(paste("--- Wilcoxon Test:", y_var, "of Short-tau vs. Long-tau ---\n"))
  print(result_unpaired)
  
  p_val <- result_unpaired$p.value
  
  # Set y-positions for annotations
  if (is.null(signif_positions)) {
    # Automatic position calculation
    if (is.null(y_limits)) {
      max_data_val <- max(df[[y_var]], na.rm = TRUE)
      high_pos <- max_data_val * 1.1
      low_pos  <- max_data_val * 1.05
    } else {
      high_pos <- y_limits[2] * 0.9
      low_pos  <- y_limits[2] * 0.8
    }
  } else {
    # Use user-provided absolute positions
    if (!is.numeric(signif_positions) || length(signif_positions) != 2) {
      stop("'signif_positions' must be a numeric vector of length 2, e.g., c(high_pos, low_pos).")
    }
    high_pos <- y_limits[2] * signif_positions[1]
    low_pos  <- y_limits[2] * signif_positions[2]
  }
  
  if (p_val < 0.05) {
    signif_y_position <- high_pos
    signif_vjust <- 0.5
  } else {
    signif_y_position <- low_pos
    signif_vjust <- 0
  }
  
  if (is.null(y_label)) {
    y_label <- tools::toTitleCase(gsub("_", " ", y_var))
  }
  
  x_labels_plotmath <- c(
    "short-t" = expression(paste("Short-", tau)),
    "long-t"  = expression(paste("Long-", tau))
  )
  
  significance_label <- function(p_value) {
    if (p_value < 0.001) "***" else if (p_value < 0.01) "**" else if (p_value < 0.05) "*" else "ns"
  }
  
  significance_size <- function(p_value) {
    if (p_value >= 0.05) 8 else 16
  }
  
  p <- ggplot(df, aes(x = tau_group, y = .data[[y_var]], color = tau_group, fill = tau_group))
  
  if (show_jitter) {
    p <- p + geom_jitter(width = 0.25, size = 3.5, alpha = 0.3, shape = 16)
  }
  
  p <- p +
    geom_boxplot(
      outlier.shape = NA,
      notch = FALSE,
      lwd = 1.2,
      alpha = 0.25,
      width = 0.5
    ) +
    labs(x = NULL, y = y_label) +
    scale_color_manual(values = c("short-t" = "#3500FF", "long-t" = "#00CAFF")) +
    scale_fill_manual(values = c("short-t" = "#3500FF", "long-t" = "#00CAFF")) +
    scale_x_discrete(labels = x_labels_plotmath) +
    theme_custom() +
    theme(legend.position = "none") +
    geom_signif(
      comparisons = list(c("short-t", "long-t")),
      annotations = significance_label(p_val),
      y_position = signif_y_position,
      textsize = significance_size(p_val),
      vjust = signif_vjust,
      color = "black"
    )
  
  if (!is.null(y_limits)) {
    p <- p +
      scale_y_continuous(breaks = seq(from = 0, to = y_limits[2], length.out = 4)) +
      coord_cartesian(ylim = y_limits)
  }
  
  return(p)
}