#' Create Comparative ggplot2 Added-Variable Plots
#'
#' Overlays added-variable plots from two different models (e.g., control and
#' inactivation) for direct comparison of predictor effects.
#'
#' @param CONTROL_MODEL The first fitted model object (the baseline/control model).
#' @param INACTIVATION_MODEL The second fitted model object for comparison.
#' @param YLAB An optional custom label for the y-axis.
#' @param bin_width The width for binning the x-axis variable for summarized points.
#' @return A list of ggplot objects, one for each predictor, showing the overlaid AV plots.

ggAVPLOTS_compare <- function(CONTROL_MODEL, INACTIVATION_MODEL, YLAB = NULL, bin_width = NULL) {
  
  control_coefs <- summary(CONTROL_MODEL)$coefficients[, 1]
  inactivation_coefs <- summary(INACTIVATION_MODEL)$coefficients[, 1]
  
  control_avplots <- avPlots.invis(CONTROL_MODEL)
  inactivation_avplots <- avPlots.invis(INACTIVATION_MODEL)
  K <- length(control_avplots)
  
  x_min <- min(sapply(control_avplots[1:4], function(x) min(x[, 1])), sapply(inactivation_avplots[1:4], function(x) min(x[, 1])))
  x_max <- max(sapply(control_avplots[1:4], function(x) max(x[, 1])), sapply(inactivation_avplots[1:4], function(x) max(x[, 1])))
  step <- 0.2
  limit <- floor(max(abs(c(x_min, x_max))) / step) * step
  x_breaks <- seq(-limit, limit, by = step)
  
  y_min <- min(sapply(control_avplots[1:4], function(x) min(x[, 2])), sapply(inactivation_avplots[1:4], function(x) min(x[, 2])))
  y_max <- max(sapply(control_avplots[1:4], function(x) max(x[, 2])), sapply(inactivation_avplots[1:4], function(x) max(x[, 2])))
  y_max <- y_max + 25
  step <- 40
  limit <- floor(max(abs(c(y_min, y_max))) / step) * step
  y_breaks <- seq(-limit, limit, by = step)
  # y_breaks <- round(seq(from = floor(y_min / 10) * 10, to = ceiling(y_max / 10) * 10, by = 45), digits = 10)
  
  color_control <- "gray"
  color_scatter <- c("#D55C7D", "#BAD55C", "#5CD5B4", "#FF7F50", "#505050")
  color_line <- c("#CA345D", "#A9CA34", "#34CAA1", "#FF6347", "#303030")
  
  GGPLOTS <- vector('list', K)
  for (i in 1:K) {
    control_data <- data.frame(control_avplots[[i]])
    control_predictor_name <- colnames(control_data)[1]
    
    inactivation_data <- data.frame(inactivation_avplots[[i]])
    inactivation_predictor_name <- colnames(inactivation_data)[1]
    
    control_binned_data <- compute_bin_stats(control_data, control_predictor_name, colnames(control_data)[2], bin_width)
    control_binned_data_with_sem <- control_binned_data[!is.na(control_binned_data$SEM), ]
    
    inactivation_binned_data <- compute_bin_stats(inactivation_data, inactivation_predictor_name, colnames(inactivation_data)[2], bin_width)
    inactivation_binned_data_with_sem <- inactivation_binned_data[!is.na(inactivation_binned_data$SEM), ]
    
    GGPLOTS[[i]] <- ggplot() +
      geom_point(data = control_data, aes(x = !!sym(control_predictor_name), y = !!sym(colnames(control_data)[2])),
                 color = "black", fill = color_control, alpha = 0.2, size = 4, shape = 21) +
      geom_point(data = control_binned_data_with_sem, aes(x = bin_mid, y = y_mean),
                 color = "black", fill = color_control, size = 10, alpha = 0.8, shape = 21) +
      geom_errorbar(data = control_binned_data_with_sem, aes(x = bin_mid, ymin = y_mean - SEM, ymax = y_mean + SEM),
                    width = 0.04, size = 1, alpha = 1) +
      geom_smooth(data = control_data, aes(x = !!sym(control_predictor_name), y = !!sym(colnames(control_data)[2])),
                  method = 'lm', se = FALSE, color = color_control, linetype = 'solid', size = 3, alpha = 0.9) +
      
      geom_point(data = inactivation_data, aes(x = !!sym(inactivation_predictor_name), y = !!sym(colnames(inactivation_data)[2])),
                 color = "black", fill = color_scatter[i], alpha = 0.2, size = 4, shape = 23) +
      geom_point(data = inactivation_binned_data_with_sem, aes(x = bin_mid, y = y_mean),
                 color = "black", fill = color_scatter[i], size = 10, alpha = 0.8, shape = 23) +
      geom_errorbar(data = inactivation_binned_data_with_sem, aes(x = bin_mid, ymin = y_mean - SEM, ymax = y_mean + SEM),
                    width = 0.04, size = 1, alpha = 1) +
      geom_smooth(data = inactivation_data, aes(x = !!sym(inactivation_predictor_name), y = !!sym(colnames(inactivation_data)[2])),
                  method = 'lm', se = FALSE, color = color_line[i], linetype = 'solid', size = 3, alpha = 0.9) +
      
      scale_x_continuous(limits = c(x_min, x_max), breaks = x_breaks) +
      scale_y_continuous(limits = c(y_min, y_max), breaks = y_breaks) +
      xlab(paste0(capitalize(gsub("_", " ", control_predictor_name)), ' | others')) +
      ylab(paste0(ifelse(is.null(YLAB),
                         capitalize(gsub("_", " ", paste0(colnames(control_data)[2], ' | others'))), YLAB))) +
      theme_custom()
  }
  
  return(GGPLOTS)
}