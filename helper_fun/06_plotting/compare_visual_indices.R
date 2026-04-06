#' Plot Back-to-Back Histograms of Modulation Indices
#'
#' Generates faceted, back-to-back ("butterfly") histograms to compare the
#' distributions of modulation indices between two neuron groups. Can optionally
#' filter data to only include neurons with significant modulation for each index.
#'
#' @param df_neurons A data frame containing modulation indices and group information.
#' @param required_vars A character vector of the column names for the indices to plot.
#' @param recode_map A named list for renaming the variables for plot facets.
#' @param grouping_var The name of the column (string) that contains the group identifiers.
#' @param significance_vars (Optional) A character vector of column names with logical
#'   flags for statistical significance. Must correspond to `required_vars`.
#' @param seed_n A random seed for reproducibility.
#' @param test_type The distribution comparison test to use ("cvm" or "ks").
#' @param legend_position A numeric vector specifying the legend position.
#' @param legend_justification A numeric vector specifying the legend justification.
#' @param median_annotation_positions A list specifying coordinates for median value labels.
#' @param y_axis_ticks A numeric vector for y-axis tick locations.
#' @param plot_ncol (Optional) The number of columns for the facet grid.
#' @param plot_nrow (Optional) The number of rows for the facet grid.
#' @return A list with the ggplot object (`plot`) and a data frame of statistical `distribution_results`.

compare_visual_indices <- function(df_neurons,
                                   required_vars,
                                   recode_map,
                                   grouping_var,
                                   significance_vars = NULL,
                                   seed_n,
                                   test_type = "cvm",
                                   legend_position = c(0.65, 0.94),
                                   legend_justification = c(0, 0),
                                   annotation_size = 8,
                                   median_annotation_positions = NULL,
                                   x_label = "Modulation index",
                                   y_axis_ticks = NULL,
                                   plot_ncol = 1,
                                   plot_nrow = NULL) {
  set.seed(seed_n)
  
  if (!all(required_vars %in% names(recode_map))) {
    stop("recode_map must include mappings for all required_vars.")
  }
  
  # --- 1. Data Preparation ---
  
  df_neurons <- mutate(df_neurons, neuron_id = row_number())
  
  df_long_values <- df_neurons %>%
    dplyr::select(neuron_id, all_of(grouping_var), all_of(required_vars)) %>%
    pivot_longer(
      cols = all_of(required_vars),
      names_to = "Variable",
      values_to = "Value"
    )
  
  if (!is.null(significance_vars)) {
    if (length(required_vars) != length(significance_vars)) {
      stop("`required_vars` and `significance_vars` must have the same length.")
    }
    sig_map <- setNames(significance_vars, required_vars)
    
    df_long_flags <- df_neurons %>%
      select(neuron_id, all_of(significance_vars)) %>%
      pivot_longer(
        cols = all_of(significance_vars),
        names_to = "SignificanceVar",
        values_to = "IsSignificant"
      )
    
    df_long_values <- df_long_values %>%
      mutate(SignificanceVar = sig_map[Variable]) %>%
      left_join(df_long_flags, by = c("neuron_id", "SignificanceVar")) %>%
      mutate(Value = if_else(IsSignificant, Value, NA_real_))
  }
  
  # --- 2. Final Processing & Outlier Removal ---
  
  df_long <- df_long_values %>%
    mutate(
      Neuron_Group = factor(.data[[grouping_var]],
                            levels = c("short-t", "long-t"),
                            labels = c("Shorter_t", "Longer_t")
      ),
      Variable = recode(Variable, !!!recode_map),
      Variable = factor(Variable, levels = unlist(recode_map))
    ) %>%
    group_by(Variable) %>%
    mutate(
      Q1 = quantile(Value, 0.25, na.rm = TRUE),
      Q3 = quantile(Value, 0.75, na.rm = TRUE),
      IQR = Q3 - Q1,
      is_outlier = (Value < (Q1 - 1.5 * IQR)) | (Value > (Q3 + 1.5 * IQR))
    ) %>%
    ungroup()
  
  df_long_plot <- filter(df_long, !is_outlier | is.na(is_outlier))
  
  # --- 3. Statistical Analysis ---
  
  medians <- df_long %>%
    group_by(Variable, Neuron_Group) %>%
    summarise(median_value = median(Value, na.rm = TRUE), .groups = "drop")
  
  safe_test <- function(data, test_type) {
    valid_data <- filter(data, !is.na(Value))
    group1 <- valid_data$Value[valid_data$Neuron_Group == "Shorter_t"]
    group2 <- valid_data$Value[valid_data$Neuron_Group == "Longer_t"]
    
    if (length(group1) < 2 || length(group2) < 2) {
      return(NA_real_)
    }
    
    tryCatch(
      {
        if (test_type == "cvm") {
          cramer.test(group1, group2)$p.value
        } else {
          ks.test(group1, group2)$p.value
        }
      },
      error = function(e) NA_real_
    )
  }
  
  distribution_results <- df_long %>%
    group_by(Variable) %>%
    summarise(p_value = safe_test(cur_data(), test_type), .groups = "drop") %>%
    mutate(
      significance_label = sapply(p_value, pvalue_to_label),
      text_size = ifelse(is.na(p_value) | significance_label == "ns", 8, 16)
    )
  
  median_labels <- medians %>%
    mutate(label = paste0("Median == ", sprintf("%.2f", median_value)))
  
  if (is.null(median_annotation_positions)) {
    median_annotation_positions <- list(
      short = list(x = -Inf, y = Inf, hjust = -0.1, vjust = 2),
      long = list(x = -Inf, y = Inf, hjust = -0.1, vjust = 3.5)
    )
  }
  
  # --- 4. Plotting ---
  histogram_plot <- ggplot() +
    geom_histogram(
      data = filter(df_long_plot, Neuron_Group == "Shorter_t"),
      aes(x = Value, y = after_stat(count / tapply(count, PANEL, sum)[PANEL] * 100), fill = Neuron_Group),
      bins = 30, alpha = 0.6
    ) +
    geom_histogram(
      data = filter(df_long_plot, Neuron_Group == "Longer_t"),
      aes(x = Value, y = after_stat(-(count / tapply(count, PANEL, sum)[PANEL] * 100)), fill = Neuron_Group),
      bins = 30, alpha = 0.6
    ) +
    geom_vline(data = filter(medians, Neuron_Group == "Shorter_t"), aes(xintercept = median_value), color = "#3500FF", linetype = "dashed", size = 1.5) +
    geom_vline(data = filter(medians, Neuron_Group == "Longer_t"), aes(xintercept = median_value), color = "#00CAFF", linetype = "dashed", size = 1.5) +
    facet_wrap(~Variable, scales = "fixed", ncol = plot_ncol, nrow = plot_nrow) +
    scale_fill_manual(
      values = c("Shorter_t" = "#3500FF", "Longer_t" = "#00CAFF"),
      labels = c(expression(paste("Short-", tau)), expression(paste("Long-", tau)))
    ) +
    scale_y_continuous(breaks = y_axis_ticks) +
    scale_size_identity() +
    geom_text(data = distribution_results, aes(label = significance_label, x = Inf, y = Inf, size = text_size), vjust = 1.5, hjust = 1.5) +
    geom_label(
      data = filter(median_labels, Neuron_Group == "Shorter_t"), aes(label = label),
      x = median_annotation_positions$short$x, y = median_annotation_positions$short$y,
      hjust = median_annotation_positions$short$hjust, vjust = median_annotation_positions$short$vjust,
      color = "#3500FF", parse = TRUE, size = annotation_size,
      fill = "white",
      label.size = NA,
      label.padding = unit(0, "lines"),
      label.r = unit(0, "lines")
    ) +
    geom_label(
      data = filter(median_labels, Neuron_Group == "Longer_t"), aes(label = label),
      x = median_annotation_positions$long$x, y = median_annotation_positions$long$y,
      hjust = median_annotation_positions$long$hjust, vjust = median_annotation_positions$long$vjust,
      color = "#00CAFF", parse = TRUE, size = annotation_size,
      fill = "white",
      label.size = NA,
      label.padding = unit(0, "lines"),
      label.r = unit(0, "lines")
    ) +
    labs(
      x = x_label,
      y = "Percentage of neurons (%)",
      fill = "Neuron Group"
    ) +
    theme_custom() +
    theme(
      strip.background = element_rect(fill = "white", color = "gray20"),
      panel.spacing = unit(1.5, "lines"),
      legend.position = legend_position,
      legend.justification = legend_justification,
      legend.background = element_rect(fill = alpha("white", 1), color = "gray20", size = 0.5),
      legend.margin = margin(6, 10, 6, 6),
      legend.key.width = unit(1.2, "cm")
    )
  
  return(list(
    plot = histogram_plot,
    distribution_results = distribution_results
  ))
}