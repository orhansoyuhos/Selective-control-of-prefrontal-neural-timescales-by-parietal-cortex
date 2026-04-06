#' Custom ggplot2 Theme
#'
#' A custom ggplot2 theme for consistent, manuscript-quality plots. It sets
#' font sizes, removes gridlines, and styles axes and legends.
#'
#' @return A ggplot2 theme object.

theme_custom <- function() {
  theme_bw(base_size = 22) +
    theme(
      plot.title = element_text(size = rel(1.2), hjust = 0.5, margin = margin(b = 15)), 
      strip.text = element_text(size = rel(1.1)), 
      axis.title = element_text(size = rel(1.2)), 
      axis.text = element_text(size = rel(1.0)),
      legend.text = element_text(size = rel(1.0)), 
      plot.caption = element_text(hjust = 0.5, vjust = 3, size = rel(1.2)),
      
      axis.title.x = element_text(margin = margin(t = 10)),
      axis.title.y = element_text(margin = margin(r = 5)),
      legend.title = element_blank(),
      legend.position = "right",
      legend.background = element_blank(),
      legend.key = element_blank(),
      legend.key.height = unit(0.8, "cm"),
      panel.grid = element_blank(),
      panel.border = element_blank(),
      axis.line = element_line(color = "gray20", size = 0.5),
      axis.ticks = element_line(color = "gray20", size = 0.5),
      text = element_text(family = "Arial", color = "gray20") 
    )
}