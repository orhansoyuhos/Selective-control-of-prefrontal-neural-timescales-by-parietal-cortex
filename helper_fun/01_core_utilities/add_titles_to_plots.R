#' Add Titles to a List of ggplot Objects
#'
#' Iterates through a list of plots and adds a corresponding title to each.
#'
#' @param plot_list A list of ggplot objects.
#' @param titles A character vector of titles, one for each plot.
#' @param font_size The font size for the titles.
#' @param margin_bottom The bottom margin for the titles in points.
#' @return A list of ggplot objects with titles added.

add_titles_to_plots <- function(plot_list, titles, font_size = 21, margin_bottom = 3) {
  for (i in seq_along(plot_list)) {
    plot_list[[i]] <- plot_list[[i]] +
      ggtitle(titles[i]) +
      theme(plot.title = element_text(
        hjust = 0.5,
        size = font_size,
        margin = margin(b = margin_bottom)
      ))
  }
  return(plot_list)
}