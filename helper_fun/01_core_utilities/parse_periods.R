#' Parse Time Period Definitions from a String
#'
#' Extracts start and end indices for "transient" and "sustained" periods from a
#' formatted string (e.g., "Transient = [35:50] | Sustained = [50:80]").
#'
#' @param input_str The formatted string defining the time periods.
#' @return A list with two elements, `transient` and `sustained`, each a numeric
#'   vector of length 2 containing the start and end indices.

parse_periods <- function(input_str) {
  periods <- strsplit(input_str, "\\|")[[1]]
  
  extract_range <- function(period_str) {
    matches <- regmatches(period_str, regexec("\\[(.*?)\\]", period_str))[[1]]
    as.numeric(unlist(strsplit(gsub("\\[|\\]", "", matches[2]), ":")))
  }
  
  transient_range <- extract_range(periods[1])
  sustained_range <- extract_range(periods[2])
  
  list(transient = transient_range, sustained = sustained_range)
}