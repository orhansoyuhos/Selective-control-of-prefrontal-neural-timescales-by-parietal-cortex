create_modality_table <- function(modality_test_results) {
  method_names <- list(
    HY  = c("Critical bandwidth test", "Hall & York, 2001"),
    FM  = c("Cramer-von Mises Test", "Fisher & Marron, 2001"),
    ACR = c("Excess mass test", "Ameijeiras-Alonso et al., 2019")
  )
  
  # Helper to format p-values as e.g. "3.59 × 10⁻²"
  format_p_10pow <- function(p, digits = 3) {
    if (is.null(p) || length(p) == 0 || is.na(p[1])) {
      return(NA_character_)
    }
    
    # use the first value if a vector is returned
    p <- p[1]
    
    # guard against exact 0 just in case
    if (p == 0) {
      return("p < 2.2 × 10⁻¹⁶")
    }
    
    sci <- format(p, scientific = TRUE, digits = digits)  # e.g. "3.590e-02"
    parts <- strsplit(sci, "e")[[1]]
    mant <- parts[1]
    exp  <- as.integer(parts[2])
    
    supers <- c(
      "0" = "⁰", "1" = "¹", "2" = "²", "3" = "³", "4" = "⁴",
      "5" = "⁵", "6" = "⁶", "7" = "⁷", "8" = "⁸", "9" = "⁹"
    )
    exp_digits <- strsplit(as.character(abs(exp)), "")[[1]]
    exp_supers <- paste0(supers[exp_digits], collapse = "")
    sign_sup   <- if (exp < 0) "⁻" else "⁺"
    
    paste0("p = ", mant, " × 10", sign_sup, exp_supers)
  }
  
  
  modality_results <- data.frame(
    Method        = character(),
    Reference     = character(),
    Group         = character(),
    TestStatistic = numeric(),
    PValue        = character(),
    stringsAsFactors = FALSE
  )
  
  for (group in names(modality_test_results)) {
    for (method in names(modality_test_results[[group]])) {
      # safety: skip unknown methods
      if (is.null(method_names[[method]])) {
        warning("Unknown method key in modality_test_results: ", method)
        next
      }
      
      test_result    <- modality_test_results[[group]][[method]]
      test_statistic <- round(test_result$statistic[1], 2)
      p_value        <- test_result$p.value
      
      p_value_formatted <- format_p_10pow(p_value, digits = 3)
      
      modality_results <- rbind(
        modality_results,
        data.frame(
          Method        = method_names[[method]][1],
          Reference     = method_names[[method]][2],
          Group         = ifelse(group == "BothMonkeys", "Both monkeys",
                                 ifelse(group == "Monkey_Q", "Monkey Q", "Monkey J")),
          TestStatistic = test_statistic,
          PValue        = p_value_formatted,
          stringsAsFactors = FALSE
        )
      )
    }
  }
  
  modality_results_grouped <- modality_results %>%
    dplyr::arrange(Method, Group) %>%
    dplyr::group_by(Method) %>%
    dplyr::mutate(
      Method    = dplyr::if_else(dplyr::row_number() == 1, Method, ""),
      Reference = dplyr::if_else(dplyr::row_number() == 1, Reference, "")
    ) %>%
    dplyr::ungroup()
  
  table_S1 <- modality_results_grouped %>%
    gt::gt() %>%
    gt::cols_label(
      Method        = "Method",
      Reference     = "Reference",
      Group         = "Monkey(s)",
      TestStatistic = "Test statistic",
      PValue        = "P value"
    ) %>%
    gt::cols_align(align = "left", columns = dplyr::everything()) %>%
    gt::opt_table_font(font = list(gt::google_font(name = "Arial"), gt::default_fonts())) %>%
    gt::tab_options(
      table.border.top.color            = "black",
      table.border.bottom.color         = "black",
      column_labels.border.bottom.color = "black",
      column_labels.border.bottom.width = gt::px(3),
      data_row.padding                  = gt::px(10),
      table.font.size                   = gt::px(20),
      table_body.hlines.style           = "none",
      table_body.hlines.color           = "white"
    ) %>%
    gt::tab_style(
      style = gt::cell_text(size = gt::px(15)),
      locations = gt::cells_body(columns = dplyr::everything())
    ) %>%
    gt::tab_style(
      style = gt::cell_text(size = gt::px(15)),
      locations = gt::cells_column_labels(columns = dplyr::everything())
    )
  
  return(table_S1)
}
