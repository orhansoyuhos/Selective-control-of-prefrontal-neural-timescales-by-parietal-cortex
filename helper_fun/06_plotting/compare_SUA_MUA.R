#' Compare the Composition of Timescale Groups by Unit Type
#'
#' This function generates a stacked bar chart showing the proportion of
#' single-units (SUA) and multi-units (MUA) within short- and long-timescale groups.
#'
#' @param tau_groups A character vector of timescale group labels ('short-t' or 'long-t').
#' @param unit_types A character vector of unit type labels ('SINGLE-UNIT' or 'MULTI-UNIT').
#' @return A ggplot object representing the stacked bar chart. Also prints the
#'         raw counts and proportions to the console.
#'
compare_SUA_MUA <- function(tau_groups, unit_types) {
  
  # 1. Create a data frame from the input data.
  df <- data.frame(
    tau_group = factor(tau_groups, levels = c("short-t", "long-t")),
    unit_type = factor(unit_types, levels = c("SINGLE-UNIT", "MULTI-UNIT"))
  )
  
  # 2. Create a contingency table to get the raw counts.
  counts_table <- table(df$tau_group, df$unit_type)
  
  # 3. Normalize the table by row to get proportions (percentages).
  proportions_table <- prop.table(counts_table, margin = 1)
  
  # 4. Convert the proportions table to a data frame for plotting with ggplot2.
  plot_df <- as.data.frame(proportions_table)
  colnames(plot_df) <- c("tau_group", "unit_type", "proportion")
  
  # 5. Create the plot using ggplot2.
  composition_plot <- ggplot(plot_df, aes(x = tau_group, y = proportion, fill = unit_type)) +
    geom_bar(stat = "identity", width = 0.5) +
    
    # 6. Format the plot for publication quality.
    scale_y_continuous(
      labels = scales::percent_format(),
      limits = c(0, 1),
      expand = c(0, 0)
    ) +
    scale_x_discrete(
      labels = c("short-t" = "Short-τ", "long-t" = "Long-τ")
    ) +
    scale_fill_manual(
      name = "Unit Type",
      values = c("SINGLE-UNIT" = "#4C72B0", "MULTI-UNIT" = "#C44E52")
    ) +
    labs(
      title = "Composition of Timescale Groups by Unit Type",
      x = "Timescale Group",
      y = "Proportion of Neurons"
    ) +
    theme_classic(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      axis.text = element_text(color = "black"),
      legend.position = "right"
    )
  
  # Print the raw counts and proportions to the console for reference.
  cat("--- Raw Counts ---\n")
  print(counts_table)
  cat("\n--- Proportions ---\n")
  print(round(proportions_table, 3))
  
  # Return the final plot object.
  return(composition_plot)
}