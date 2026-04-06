#' Save ggplot Object in PDF + PNG
#'
#' Saves a given ggplot object as a PDF and a PNG
#' file in a specified directory.
#'
#' @param plot The ggplot object to save.
#' @param base_filename The base name for the output files (without extension).
#' @param dir_path The directory path where the plots will be saved.
#' @param dpi The resolution (dots per inch) for the saved PNG image.
#' @param width The width of the output plot in inches.
#' @param height The height of the output plot in inches.
#' @return This function does not return a value; it is called for its side effect of saving files.

save_plots <- function(plot, base_filename, dir_path, dpi = 300,
                       width = 10, height = 10) {
  
  pdf_filename <- file.path(dir_path, paste0(base_filename, ".pdf"))
  png_filename <- file.path(dir_path, paste0(base_filename, ".png"))
  
  # PDF: cairo device (better font handling)
  ggsave(pdf_filename, plot = plot, device = cairo_pdf,
         width = width, height = height, units = "in")
  
  # PNG: standard png device, but render via cairo backend
  ggsave(png_filename, plot = plot, device = "png",
         width = width, height = height, units = "in",
         dpi = dpi, type = "cairo")
  
  cat(sprintf("Saved plots as PDF and PNG to: %s\n", dir_path))
}
