#' Plot Laminar Probability
#'
#' @description
#' Plots laminar probability and optionally performs a significance test
#' on grouped channels (superficial vs. deep layers).
#'
#' @param neuron_df A data frame containing neuron data. Must include
#'   columns 'ch_id', 'tau_group', and 'session'.
#' @param short_group_name A string for the name of the 'short' group in the
#'   'tau_group' column.
#' @param long_group_name A string for the name of the 'long' group in the
#'   'tau_group' column.
#' @param pool_sessions A logical value. If TRUE, data from all sessions is
#'   pooled. If FALSE, probabilities are calculated per session and then
#'   averaged. Defaults to FALSE.
#' @param plot_together A logical value. If TRUE, both groups are plotted on the
#'   same axes. If FALSE, they are plotted on separate facets. Defaults to FALSE.
#' @param perform_stats A logical value. If TRUE and pool_sessions is FALSE,
#'   a Wilcoxon signed-rank test is performed on neuron counts in superficial
#'   vs. deep layers. Defaults to TRUE.
#'
#' @return A ggplot object. Also prints statistical results to the console.

plot_laminar_probability <- function(
    neuron_df,
    short_group_name,
    long_group_name,
    pool_sessions = FALSE,
    plot_together = TRUE,
    perform_stats = TRUE
) {
  
  df_cropped <- neuron_df %>%
    filter(ch_id %in% 1:16)
  
  # --- 1. Calculate Probabilities (for plotting) ---
  if (pool_sessions) {
    plot_data <- df_cropped %>%
      filter(tau_group %in% c(short_group_name, long_group_name)) %>%
      count(tau_group, ch_id) %>%
      group_by(tau_group) %>%
      mutate(mean = n / sum(n)) %>%
      ungroup() %>%
      complete(tau_group, ch_id = 1:16, fill = list(n = 0, mean = 0)) %>%
      mutate(sem = 0)
    
  } else {
    session_probs <- df_cropped %>%
      filter(tau_group %in% c(short_group_name, long_group_name)) %>%
      count(session, tau_group, ch_id) %>%
      group_by(session, tau_group) %>%
      mutate(prob = n / sum(n)) %>%
      ungroup()
    
    plot_data <- session_probs %>%
      complete(session, tau_group, ch_id = 1:16, fill = list(n = 0, prob = 0)) %>%
      group_by(tau_group, ch_id) %>%
      summarise(
        mean = mean(prob, na.rm = TRUE),
        sem = sd(prob, na.rm = TRUE) / sqrt(n()),
        .groups = "drop"
      ) %>%
      replace_na(list(sem = 0))
  }
  
  # --- 2. Perform and Print Grouped Statistical Test ---
  if (perform_stats && !pool_sessions) {
    
    stats_counts <- df_cropped %>%
      mutate(layer = ifelse(ch_id <= 8, "Superficial (Ch 1-8)", "Deep (Ch 9-16)")) %>%
      count(session, layer, tau_group) %>%
      pivot_wider(names_from = tau_group, values_from = n, values_fill = 0)
    
    run_test <- function(layer_name) {
      layer_data <- stats_counts %>% filter(layer == layer_name)
      
      if (nrow(layer_data) < 2) {
        return(list(p_value = NA, short_median = NA, long_median = NA))
      }
      
      test_result <- wilcox.test(
        layer_data[[short_group_name]],
        layer_data[[long_group_name]],
        paired = TRUE
      )
      
      return(list(
        p_value = test_result$p.value,
        short_median = median(layer_data[[short_group_name]]),
        long_median = median(layer_data[[long_group_name]])
      ))
    }
    
    superficial_res <- run_test("Superficial (Ch 1-8)")
    deep_res <- run_test("Deep (Ch 9-16)")
    
    results_df <- data.frame(
      Layer = c("Superficial (Ch 1-8)", "Deep (Ch 9-16)"),
      `Median Short Count` = c(superficial_res$short_median, deep_res$short_median),
      `Median Long Count` = c(superficial_res$long_median, deep_res$long_median),
      `P-Value` = c(superficial_res$p_value, deep_res$p_value),
      check.names = FALSE
    )
    
    cat("\n--- Laminar Group Statistical Results ---\n")
    cat("Wilcoxon test on total neuron counts within layers across sessions.\n")
    print(format(results_df, digits = 4))
    
  }
  
  # --- 3. Create Plots ---
  
  spacing_um <- 150
  
  plot_data <- plot_data %>%
    mutate(
      tau_group = factor(tau_group,
                         levels = c(short_group_name, long_group_name),
                         labels = c("paste(\"Short-\", tau)", "paste(\"Long-\", tau)")
      ),
      # Corrected depth calculation: ch1 is now at 0 µm
      depth_um = (ch_id - 1) * spacing_um
    )
  
  color_palette <- setNames(
    c("#3500FF", "#00CAFF"),
    c("paste(\"Short-\", tau)", "paste(\"Long-\", tau)")
  )
  
  # Update the breaks for the depth coordinates (ch1=0, ch8=1050, etc.)
  depth_breaks <- (c(1, 8, 16) - 1) * spacing_um
  
  p <- ggplot(plot_data, aes(x = depth_um, y = mean, group = tau_group)) +
    geom_line(aes(color = tau_group), linewidth = 1) +
    geom_ribbon(
      aes(ymin = mean - sem, ymax = mean + sem, fill = tau_group),
      alpha = 0.3,
      linetype = 0
    ) +
    coord_flip() +
    scale_x_reverse(limits = c(16 * spacing_um, -50), breaks = depth_breaks) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
    scale_color_manual(
      name = NULL,
      values = color_palette,
      labels = scales::parse_format()
    ) +
    scale_fill_manual(
      name = NULL,
      values = color_palette,
      labels = scales::parse_format()
    ) +
    labs(
      y = "Probability",
      x = "Recording depth (\u00B5m)",
      title = NULL
    ) +
    theme_custom() +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(color = "grey90", linetype = "dashed", linewidth = 0.5),
      panel.grid.minor = element_blank(),
      strip.background = element_rect(fill = "white", color = "black"),
      panel.spacing = unit(1, "lines")
    )
  
  if (!plot_together) {
    p <- p + facet_wrap(~tau_group, labeller = label_parsed) +
      theme(legend.position = "none")
  } else {
    p <- p +
      theme(
        legend.position = c(0.92, 0.05),
        legend.justification = c("right", "bottom"),
        legend.background = element_rect(fill = alpha("white", 0.5), color = NA)
      )
  }
  
  print(p)
  return(invisible(p))
}