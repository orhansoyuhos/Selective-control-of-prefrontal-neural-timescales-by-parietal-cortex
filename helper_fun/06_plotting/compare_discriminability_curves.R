#' Plot Faceted Neuron-Dropping Difference Curves (REVISED)
#'
#' This general-purpose function takes pre-processed data for two conditions,
#' calculates difference curves, and generates a faceted ggplot object. It correctly
#' extracts neuron counts from the data.
#'
#' @param control_data The master list of PROCESSED control data.
#' @param inactivation_data The master list of PROCESSED inactivation data.
#' @param trial_type_info The list containing stimulus labels.
#' @param y_label The label for the y-axis.
#' @param y_breaks A numeric vector for y-axis ticks.
#' @param y_limits A numeric vector for y-axis limits.
#' @param significance_color The color for inter-group significance markers.
#' @return A single, faceted ggplot plot object.
compare_discriminability_curves <- function(control_data, inactivation_data, trial_type_info,
                                            y_label, y_breaks, y_limits,
                                            significance_color = "gray40") {
  
  # Helper to prepare difference data for one group
  prepare_diff_data <- function(dc, di, group_name, n_neurons_vec) {
    diff_matrix <- ((di - dc) / dc) * 100
    diff_means <- rowMeans(diff_matrix, na.rm = TRUE)
    diff_ci <- 1.96 * apply(diff_matrix, 1, function(x) sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x))))
    df <- data.frame(
      Neuron = n_neurons_vec,
      Value = diff_means,
      Lower = diff_means - diff_ci,
      Upper = diff_means + diff_ci,
      Group = group_name
    )
    p_vals <- p.adjust(sapply(1:nrow(dc), function(i) {
      tryCatch(wilcox.test(dc[i, ], di[i, ])$p.value, error = function(e) NA)
    }), method = "BH")
    df$Significance <- ifelse(p_vals < 0.05, "Significant", "Not Significant")
    return(df)
  }
  
  plot_combinations <- list(
    list(stim = "ssc", prd = "transient"),
    list(stim = "ssc", prd = "sustained"),
    list(stim = "psc", prd = "transient"),
    list(stim = "psc", prd = "sustained")
  )
  
  all_diff_list <- list()
  all_intergroup_sig_list <- list()
  
  for (combo in plot_combinations) {
    control_short_df <- control_data[[combo$stim]][["short"]]$processed[[combo$prd]]
    inact_short_df   <- inactivation_data[[combo$stim]][["short"]]$processed[[combo$prd]]
    control_long_df  <- control_data[[combo$stim]][["long"]]$processed[[combo$prd]]
    inact_long_df    <- inactivation_data[[combo$stim]][["long"]]$processed[[combo$prd]]

    common_neurons <- Reduce(intersect, list(
      control_short_df$n_neurons,
      inact_short_df$n_neurons,
      control_long_df$n_neurons,
      inact_long_df$n_neurons
    ))
    
    control_short_df <- control_short_df[control_short_df$n_neurons %in% common_neurons, ]
    inact_short_df   <- inact_short_df[inact_short_df$n_neurons %in% common_neurons, ]
    control_long_df  <- control_long_df[control_long_df$n_neurons %in% common_neurons, ]
    inact_long_df    <- inact_long_df[inact_long_df$n_neurons %in% common_neurons, ]
    
    n_neurons_vec <- common_neurons
    
    control_short <- as.matrix(control_short_df[, -1])
    inact_short   <- as.matrix(inact_short_df[, -1])
    control_long  <- as.matrix(control_long_df[, -1])
    inact_long    <- as.matrix(inact_long_df[, -1])
    
    diff_short <- prepare_diff_data(control_short, inact_short, "Short tau", n_neurons_vec)
    diff_long  <- prepare_diff_data(control_long, inact_long, "Long tau", n_neurons_vec)
    
    inter_p_vals <- p.adjust(sapply(1:nrow(control_short), function(i) {
      tryCatch(wilcox.test(
        inact_short[i, ] - control_short[i, ],
        inact_long[i, ] - control_long[i, ]
      )$p.value, error = function(e) NA)
    }), method = "BH")
    
    inter_sig <- data.frame(
      Neuron = n_neurons_vec,
      Significance = ifelse(inter_p_vals < 0.05, "Significant", "Not Significant")
    )
    
    facet_label <- paste(trial_type_info[[combo$stim]]$type, combo$prd)
    diff_short$Facet <- facet_label
    diff_long$Facet <- facet_label
    inter_sig$Facet <- facet_label
    
    all_diff_list[[length(all_diff_list) + 1]] <- rbind(diff_short, diff_long)
    all_intergroup_sig_list[[length(all_intergroup_sig_list) + 1]] <- inter_sig
  }
  
  final_diff_data <- do.call(rbind, all_diff_list)
  final_intergroup_sig <- do.call(rbind, all_intergroup_sig_list)
  
  final_diff_data$Group <- factor(final_diff_data$Group, levels = c("Short tau", "Long tau"))
  facet_levels <- unique(final_diff_data$Facet)
  final_diff_data$Facet <- factor(final_diff_data$Facet, levels = facet_levels)
  final_intergroup_sig$Facet <- factor(final_intergroup_sig$Facet, levels = facet_levels)
  
  short_tau_color <- "#3500FF"
  long_tau_color <- "#00CAFF"
  
  plot_range <- y_limits[2] - y_limits[1]
  tick_height <- plot_range / 60
  row_spacing <- tick_height * 1.5
  
  p <- ggplot(final_diff_data, aes(x = Neuron, y = Value, color = Group, fill = Group)) +
    facet_wrap(~Facet, nrow = 1) +
    geom_ribbon(aes(ymin = Lower, ymax = Upper), alpha = 0.3, linetype = 0) +
    geom_line(size = 1, alpha = 0.9) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
    labs(x = "Number of Neurons", y = y_label) +
    scale_x_continuous(breaks = seq(0, 120, by = 40), limits = c(0, 120)) +
    scale_y_continuous(name = y_label, breaks = y_breaks) +
    coord_cartesian(ylim = y_limits) +
    scale_color_manual(
      values = c("Short tau" = short_tau_color, "Long tau" = long_tau_color),
      labels = c(expression(paste("Short-", tau)), expression(paste("Long-", tau)))
    ) +
    scale_fill_manual(
      values = c("Short tau" = short_tau_color, "Long tau" = long_tau_color),
      labels = c(expression(paste("Short-", tau)), expression(paste("Long-", tau)))
    ) +
    theme_custom() +
    theme(
      legend.position = c(0.14, 0.35),
      legend.justification = c("right", "top"),
      legend.title = element_blank(),
      strip.background = element_rect(fill = "white", color = "black"),
      strip.text = element_text(),
      panel.spacing.x = unit(1.4, "lines") 
    ) +
    
    geom_segment(
      data = subset(final_intergroup_sig, Significance == "Significant"),
      aes(x = Neuron, xend = Neuron, y = y_limits[1], yend = y_limits[1] + tick_height),
      color = significance_color, size = 0.5, inherit.aes = FALSE
    ) +
    geom_segment(
      data = subset(final_diff_data, Group == "Long tau" & Significance == "Significant"),
      aes(x = Neuron, xend = Neuron, y = y_limits[1] + row_spacing, yend = y_limits[1] + row_spacing + tick_height),
      color = long_tau_color, size = 0.5, inherit.aes = FALSE
    ) +
    geom_segment(
      data = subset(final_diff_data, Group == "Short tau" & Significance == "Significant"),
      aes(x = Neuron, xend = Neuron, y = y_limits[1] + (2 * row_spacing), yend = y_limits[1] + (2 * row_spacing) + tick_height),
      color = short_tau_color, size = 0.5, inherit.aes = FALSE
    )
  
  return(p)
}

