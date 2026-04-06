#' Plot Cumulative Distributions of Visual Onset Latencies
#'
#' Creates an empirical cumulative distribution function (ECDF) plot to compare
#' the distributions of visual onset latencies between two groups of neurons.
#'
#' @param group_1 A numeric vector of onset times for the first group.
#' @param group_2 A numeric vector of onset times for the second group.
#' @param group_1_name The name for the first group.
#' @param group_2_name The name for the second group.
#' @param seed_n A random seed for reproducibility of the statistical test.
#' @param R_data_img The file path to the directory containing experiment schematic images.
#' @param prefix (Optional) A string ("SSC" or "PSC") to load a specific schematic image.
#' @param group_name (Optional) A string to dynamically set plot colors.
#' @param bin_width The width of the time bins in milliseconds.
#' @return A ggplot object showing the ECDF curves.

plot_cumulative_visual_onsets <- function(group_1, group_2, group_1_name, group_2_name, seed_n, R_data_img,
                                          prefix = NULL, group_name = NULL, bin_width = 10) {
  
  significance_label <- function(p_value) {
    if (p_value < 0.001) "***" else if (p_value < 0.01) "**" else if (p_value < 0.05) "*" else "ns"
  }
  
  if (!is.null(prefix)) {
    my_image <- grid::rasterGrob(as.raster(png::readPNG(paste0(R_data_img, prefix, "_exp.png"))))
  }
  
  group_1 <- group_1[!is.na(group_1)]
  group_2 <- group_2[!is.na(group_2)]
  
  set.seed(seed_n)
  test_result <- cramer::cramer.test(group_1, group_2)
  p_value <- test_result$p.value
  print(p_value)
  significance <- significance_label(p_value)
  
  group1_mean <- round(mean(group_1))
  group1_median <- round(median(group_1))
  group1_n <- length(group_1)
  group2_mean <- round(mean(group_2))
  group2_median <- round(median(group_2))
  group2_n <- length(group_2)
  
  legend_1 <- if (endsWith(group_1_name[1], "t")) {
    paste0(substr(group_1_name[1], 1, nchar(group_1_name[1])-2), "-")
  } else { group_1_name[1] }
  legend_2 <- if (endsWith(group_2_name[1], "t")) {
    paste0(substr(group_2_name[1], 1, nchar(group_2_name[1])-2), "-")
  } else { group_2_name[1] }
  
  labels <- if (endsWith(group_1_name[1], "t")) {
    c(bquote(.(legend_1) * tau ~ "(n=" * .(group1_n) * ", mean=" * .(group1_mean) * ", median=" * .(group1_median) * ")"),
      bquote(.(legend_2) * tau ~ "(n=" * .(group2_n) * ", mean=" * .(group2_mean) * ", median=" * .(group2_median) * ")"))
  } else {
    c(bquote(.(legend_1) * " (n=" * .(group1_n) * ", mean=" * .(group1_mean) * ", median=" * .(group1_median) * ")"),
      bquote(.(legend_2) * " (n=" * .(group2_n) * ", mean=" * .(group2_mean) * ", median=" * .(group2_median) * ")"))
  }
  
  
  data <- data.frame(
    Onset = c(group_1, group_2),
    Group = factor(rep(c(group_1_name, group_2_name), c(length(group_1), length(group_2))),
                   levels = c(group_1_name, group_2_name))
  )
  
  tau_palette <- if (group_1_name[1] == "Control") {
    if (group_name[1] == "Short t") c("#3500FF", "#808080") else c("#00CAFF", "#808080")
  } else { c("#3500FF", "#00CAFF") }
  
  figure <- ggplot(data, aes(x = Onset, color = Group)) +
    stat_ecdf(geom = "step", size = 1.5) +
    scale_color_manual(values = tau_palette, labels = labels) +
    labs(x = "Onset latency (ms)", y = "Cumulative probability", color = "Group") +
    annotate("text", x = 460, y = 0.88, label = significance,
             size = ifelse(p_value >= 0.05, 8, 16),
             vjust = if(significance == "ns") -0.1 else 0.5, hjust = 0) +
    theme_custom() +
    theme(legend.position = c(0.62, 0.1)) +
    xlim(0, 500)
  
  if (!is.null(prefix)) {
    figure <- figure + annotation_custom(my_image, xmin = -10, xmax = 90, ymin = 0.75, ymax = 1.1)
  }
  
  return(figure)
}