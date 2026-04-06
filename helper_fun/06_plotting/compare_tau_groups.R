#' Compare and Plot Properties Between Tau Groups (Mandatory Vars)
#'
#' Creates violin/box plots comparing neural properties between short- and
#' long-tau groups. This version requires the user to explicitly provide the
#' variables and labels to be plotted.
#'
#' @param df The data frame containing neural properties.
#' @param condition A character for the experimental condition: 'c' (control) or 'delta' (inactivation-control).
#' @param plot_vars A character vector of column names from `df` to plot.
#' @param var_labels_text A character vector of text labels for the report table.
#' @param var_labels_expr A vector of expressions for plot y-axis labels.
#' @param monkey A character for filtering by monkey: "JQ" (both), "J", or "Q".
#' @return A list containing statistical results and a list of ggplot objects.

compare_tau_groups <- function(df, condition,
                               plot_vars, var_labels_text, var_labels_expr,
                               monkey = "JQ") {
  
  if (!condition %in% c("c", "delta")) {
    stop("Invalid condition. Use 'c' for control or 'delta' for inactivation.")
  }
  if (length(plot_vars) != length(var_labels_text) || length(plot_vars) != length(var_labels_expr)) {
    stop("`plot_vars`, `var_labels_text`, and `var_labels_expr` must all have the same length.")
  }
  
  if (monkey == "Q") {
    df <- df[df$monkey == "Q", ]
  } else if (monkey == "J") {
    df <- df[df$monkey == "J", ]
  }
  
  plots <- list()
  report_table_vs_zero <- data.frame()
  report_table_vs_each_other <- data.frame()
  
  x_labels_plotmath <- c(
    "short-t" = expression(paste("Short-", tau)),
    "long-t"  = expression(paste("Long-", tau))
  )
  
  for (idx in seq_along(plot_vars)) {
    param       <- plot_vars[idx]
    y_name_text <- var_labels_text[idx]
    y_name_expr <- var_labels_expr[idx]
    
    if (!param %in% names(df)) {
      warning(paste("Variable '", param, "' not found. Skipping.", sep = ""))
      next
    }
    
    group_short <- df[df$tau_group == "short-t", ][[param]]
    group_long  <- df[df$tau_group == "long-t", ][[param]]
    
    # Sample sizes (excluding NA)
    n_short <- sum(!is.na(group_short))
    n_long  <- sum(!is.na(group_long))
    
    result_unpaired      <- calculate_wilcoxon_effectSize_twoSample(group_short, group_long, paired = FALSE)
    result_short_vs_zero <- calculate_wilcoxon_effectSize_oneSample(group_short, mu = 0)
    result_long_vs_zero  <- calculate_wilcoxon_effectSize_oneSample(group_long,  mu = 0)
    
    # Report vs zero (now includes N)
    report_table_vs_zero <- rbind(
      report_table_vs_zero,
      data.frame(
        Variable          = y_name_text,
        Group             = "short-t",
        N                 = n_short,
        Median            = result_short_vs_zero$median_group,
        Mean              = mean(group_short, na.rm = TRUE),
        P_Value_vs_Zero   = result_short_vs_zero$p_value,
        Effect_Size_vs_Zero = result_short_vs_zero$effect_size,
        stringsAsFactors  = FALSE
      ),
      data.frame(
        Variable          = y_name_text,
        Group             = "long-t",
        N                 = n_long,
        Median            = result_long_vs_zero$median_group,
        Mean              = mean(group_long, na.rm = TRUE),
        P_Value_vs_Zero   = result_long_vs_zero$p_value,
        Effect_Size_vs_Zero = result_long_vs_zero$effect_size,
        stringsAsFactors  = FALSE
      )
    )
    
    # Report short vs long (now includes N_Short and N_Long)
    report_table_vs_each_other <- rbind(
      report_table_vs_each_other,
      data.frame(
        Variable              = y_name_text,
        Comparison            = "Short vs Long",
        N_Short               = n_short,
        N_Long                = n_long,
        Median_Shorter        = result_short_vs_zero$median_group,
        Median_Longer         = result_long_vs_zero$median_group,
        P_Value_Comparison    = result_unpaired$p_value,
        Effect_Size_Comparison = result_unpaired$effect_size,
        stringsAsFactors      = FALSE
      )
    )
    
    combined_data <- data.frame(
      Group = factor(
        rep(c("short-t", "long-t"), times = c(length(group_short), length(group_long))),
        levels = c("short-t", "long-t")
      ),
      Value = c(group_short, group_long)
    )
    
    value_range        <- range(combined_data$Value, na.rm = TRUE)
    breaks_y           <- pretty(value_range)
    max_value          <- max(combined_data$Value, na.rm = TRUE)
    signif_y_position  <- max_value
    
    significance_label <- function(p_value) {
      if (p_value < 0.001) "***"
      else if (p_value < 0.01) "**"
      else if (p_value < 0.05) "*"
      else "ns"
    }
    significance_size <- function(p_value) {
      if (p_value >= 0.05) 8 else 16
    }
    vjust_adjustment <- function(signif_text, offset) {
      if (signif_text == "ns") 0.5 - offset else 0.5
    }
    
    p <- ggplot(combined_data, aes(x = Group, y = Value, color = Group)) +
      geom_violin(size = 1.2) +
      geom_boxplot(
        size = 1.3,
        outlier.shape = NA,
        notch = FALSE,
        lwd = 0.7,
        alpha = 0.5,
        width = 0.5,
        position = position_dodge(width = 0.75)
      ) +
      geom_jitter(width = 0.35, size = 3.5, alpha = 0.4, shape = 1, fill = NA) +
      labs(x = NULL, y = y_name_expr) +
      scale_color_manual(values = c("short-t" = "#3500FF", "long-t" = "#00CAFF")) +
      scale_y_continuous(breaks = breaks_y, limits = c(breaks_y[1], signif_y_position * 1.2)) +
      theme_custom() +
      theme(legend.position = "none", axis.title.x = element_blank()) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
      geom_signif(
        comparisons = list(c("short-t", "short-t")),
        annotations = significance_label(result_short_vs_zero$p_value),
        y_position  = signif_y_position * 0.90,
        vjust       = vjust_adjustment(significance_label(result_short_vs_zero$p_value), offset = 0.7),
        tip_length  = 0,
        textsize    = significance_size(result_short_vs_zero$p_value),
        color       = "#3500FF"
      ) +
      geom_signif(
        comparisons = list(c("long-t", "long-t")),
        annotations = significance_label(result_long_vs_zero$p_value),
        y_position  = signif_y_position * 0.90,
        vjust       = vjust_adjustment(significance_label(result_long_vs_zero$p_value), offset = 0.7),
        tip_length  = 0,
        textsize    = significance_size(result_long_vs_zero$p_value),
        color       = "#00CAFF"
      ) +
      geom_signif(
        comparisons = list(c("short-t", "long-t")),
        annotations = significance_label(result_unpaired$p_value),
        y_position  = signif_y_position * 1.12,
        vjust       = vjust_adjustment(significance_label(result_unpaired$p_value), offset = 0.7),
        textsize    = significance_size(result_unpaired$p_value),
        color       = "black"
      ) +
      scale_x_discrete(labels = x_labels_plotmath)
    
    plots[[param]] <- p
  }
  
  return(list(
    report_table_vs_zero       = report_table_vs_zero,
    report_table_vs_each_other = report_table_vs_each_other,
    plots                      = plots
  ))
}
