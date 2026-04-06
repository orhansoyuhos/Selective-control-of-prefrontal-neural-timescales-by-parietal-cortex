#' Create ggplot2 Added-Variable Plots
#'
#' Takes a model object, extracts data for added-variable (AV) plots, and
#' generates custom AV plots using ggplot2, including binned data points.
#'
#' @param MODEL A model object (e.g., from `lm` or `rlm`).
#' @param YLAB An optional custom label for the y-axis.
#' @param bin_width The width for binning the x-axis variable for summarized points.
#' @return A list of ggplot objects, one for each predictor in the model.

ggAVPLOTS <- function(MODEL, YLAB = NULL, bin_width = NULL) {
  
  model_summary <- summary(MODEL)
  coefs <- model_summary$coefficients[, 1]
  
  AVPLOTS <- avPlots.invis(MODEL)
  K <- length(AVPLOTS)
  
  x_min = min(min(AVPLOTS[[1]][,1]), min(AVPLOTS[[2]][,1]), min(AVPLOTS[[3]][,1]), min(AVPLOTS[[4]][,1])) 
  x_max = max(max(AVPLOTS[[1]][,1]), max(AVPLOTS[[2]][,1]), max(AVPLOTS[[3]][,1]), max(AVPLOTS[[4]][,1]))  
  step <- 0.2
  limit <- floor(max(abs(c(x_min, x_max))) / step) * step
  x_breaks <- seq(-limit, limit, by = step)
  
  y_min <- min(min(AVPLOTS[[1]][,2]), min(AVPLOTS[[2]][,2]), min(AVPLOTS[[3]][,2]), min(AVPLOTS[[4]][,2])) 
  y_max <- max(max(AVPLOTS[[1]][,2]), max(AVPLOTS[[2]][,2]), max(AVPLOTS[[3]][,2]), max(AVPLOTS[[4]][,2]))  
  y_max <- y_max + 25
  y_breaks <- round(seq(from = floor(y_min / 10) * 10, to = ceiling(y_max / 10) * 10, by = 45), digits = 10)
  
  color_scatter <- c("#D55C7D", "#BAD55C", "#5CD5B4", "#FF7F50", "#505050")
  color_line <- c("#CA345D", "#A9CA34", "#34CAA1", "#FF6347", "#303030")
  
  GGPLOTS <- vector('list', K + 1)
  for (i in 1:K) {
    DATA <- data.frame(AVPLOTS[[i]])
    predictor_name <- colnames(DATA)[1]
    slope <- coefs[predictor_name]
    
    binned_data <- compute_bin_stats(DATA, predictor_name, colnames(DATA)[2], bin_width)
    binned_data_with_sem <- binned_data[!is.na(binned_data$SEM), ]
    
    GGPLOTS[[i]] <- ggplot(binned_data_with_sem, aes(x = bin_mid, y = y_mean)) +
      geom_point(data = DATA, aes(x = !!sym(predictor_name), y = !!sym(colnames(DATA)[2])),
                 color = "gray", alpha = 0.2, size = 4) +
      geom_point(color = color_scatter[i], size = 10, alpha = 0.8) +
      geom_errorbar(aes(ymin = y_mean - SEM, ymax = y_mean + SEM),
                    width = 0.04, size = 1,  alpha = 1) +
      geom_smooth(data = DATA, aes(x = !!sym(predictor_name), y = !!sym(colnames(DATA)[2])),
                  method = 'lm', se = FALSE, color = color_line[i],
                  linetype = 'solid', size = 3,  alpha = 0.9) +
      scale_x_continuous(limits = c(x_min, x_max), breaks = x_breaks) +
      scale_y_continuous(limits = c(y_min, y_max), breaks = y_breaks) +
      xlab(paste0(capitalize(gsub("_", " ", predictor_name)), ' | others')) +
      ylab(paste0(ifelse(is.null(YLAB),
                         capitalize(gsub("_", " ", paste0(colnames(DATA)[2], ' | others'))), YLAB))) +
      theme_custom()
    
    annotation_text <- paste0("Slope: ", round(slope, 2))
    
    GGPLOTS[[i]] <- GGPLOTS[[i]] +
      annotate("text", x = -0.44, y = 88.1, label = annotation_text,
               hjust = 0, vjust = 1, size = 7, colour = "black")
  }
  
  return(GGPLOTS)
}