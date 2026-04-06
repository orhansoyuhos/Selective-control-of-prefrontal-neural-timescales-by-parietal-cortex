#' Create a Parameter Plot with Insets
create_inset_plot <- function(data_list, param, main_plot_params,
                              inset_plot_params, inset_types, inset_coords) {
  
  # Generate the main faceted plot
  main_plot <- do.call(plot_parameter_distributions, c(
    list(data_list = data_list, param = param),
    main_plot_params
  ))
  
  # Create a list of individual inset plots
  inset_plots <- lapply(inset_types, function(type) {
    do.call(plot_parameter_distributions, c(
      list(
        data_list = data_list,
        param = param,
        selected_types = type,
        facet = FALSE,
        remove_y_title = TRUE,
        remove_x_ticks = TRUE
      ),
      inset_plot_params
    )) +
      theme(
        axis.line = element_line(linetype = "dashed"),
        plot.background = element_rect(color = "grey50", size = 0.5)
      )
  })
  
  # Convert insets to graphical objects (grobs)
  inset_grobs <- lapply(inset_plots, ggplotGrob)
  
  # Assemble the final plot with insets
  composite_plot <- ggdraw() +
    draw_plot(main_plot, 0, 0, 1, 1)
  
  for (i in seq_along(inset_grobs)) {
    coords <- inset_coords[[i]]
    composite_plot <- composite_plot +
      draw_plot(inset_grobs[[i]], coords$x, coords$y, coords$w, coords$h)
  }
  
  return(composite_plot)
}