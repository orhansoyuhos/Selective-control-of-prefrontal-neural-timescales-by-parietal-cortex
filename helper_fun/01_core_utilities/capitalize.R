#' Capitalize the First Letter of a String
#'
#' A simple utility function to convert the first character of a string to uppercase.
#'
#' @param string The input character string.
#' @return The capitalized string.

capitalize <- function(string) {
  return(paste0(toupper(substr(string, 1, 1)), substr(string, 2, nchar(string))))
}