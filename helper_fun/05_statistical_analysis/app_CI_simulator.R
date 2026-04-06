# R Shiny App: Neuron-Dropping Chance CI Simulator

library(shiny)
library(ggplot2)

# ==============================================================================
# Helper function to calculate CI data 
# ==============================================================================
calculate_ci_data <- function(min_neurons, max_neurons, n_classes, base_trials, growth_rate) {
  
  # Pre-allocate a data frame for efficiency
  neuron_counts <- min_neurons:max_neurons
  n_points <- length(neuron_counts)
  df <- data.frame(
    n_neurons = neuron_counts,
    lower_ci = numeric(n_points),
    upper_ci = numeric(n_points),
    chance_level = numeric(n_points)
  )
  
  chance_prob <- 1 / n_classes
  
  for (i in 1:n_points) {
    n <- df$n_neurons[i]
    
    # The formula for simulating trial counts
    simulated_n_trials <- round(base_trials + ((n - min_neurons) * growth_rate))
    
    # Use qbinom to get the binomial inverse cumulative distribution function
    lower_count <- qbinom(0.025, simulated_n_trials, chance_prob)
    upper_count <- qbinom(0.975, simulated_n_trials, chance_prob)
    
    df$lower_ci[i] <- (lower_count / simulated_n_trials) * 100
    df$upper_ci[i] <- (upper_count / simulated_n_trials) * 100
    df$chance_level[i] <- chance_prob * 100
  }
  
  return(df)
}


# ==============================================================================
# Define UI for application
# ==============================================================================
ui <- fluidPage(
  
  # App title
  titlePanel("Neuron-Dropping Chance CI Simulator"),
  
  # Sidebar layout with input and output definitions
  sidebarLayout(
    
    # Sidebar panel for inputs
    sidebarPanel(
      
      h3("Curve 1 Parameters", style = "color: #3b82f6;"), # Blue
      numericInput("classes1", "Number of Classes", value = 2, min = 2, step = 1),
      numericInput("baseTrials1", "Base Trials (at min neurons)", value = 15, min = 5),
      numericInput("growthRate1", "Trial Growth Rate (per neuron)", value = 0.166, step = 0.01),
      
      hr(),
      
      h3("Curve 2 Parameters", style = "color: #10b981;"), # Green
      numericInput("classes2", "Number of Classes", value = 4, min = 2, step = 1),
      numericInput("baseTrials2", "Base Trials (at min neurons)", value = 20, min = 5),
      numericInput("growthRate2", "Trial Growth Rate (per neuron)", value = 0.1, step = 0.01),
      
      hr(),
      
      h3("General Plot Parameters"),
      numericInput("minNeurons", "Min Neurons", value = 3, min = 1),
      numericInput("maxNeurons", "Max Neurons", value = 120, min = 10)
    ),
    
    # Main panel for displaying outputs
    mainPanel(
      plotOutput("ciPlot", height = "600px")
    )
  )
)

# ==============================================================================
# Define server logic to draw the plot
# ==============================================================================
server <- function(input, output) {
  
  # Reactive expression for Curve 1 data
  data1 <- reactive({
    req(input$minNeurons, input$maxNeurons, input$classes1, input$baseTrials1, input$growthRate1)
    df <- calculate_ci_data(input$minNeurons, input$maxNeurons, input$classes1, input$baseTrials1, input$growthRate1)
    df$Curve <- "Curve 1"
    df
  })
  
  # Reactive expression for Curve 2 data
  data2 <- reactive({
    req(input$minNeurons, input$maxNeurons, input$classes2, input$baseTrials2, input$growthRate2)
    df <- calculate_ci_data(input$minNeurons, input$maxNeurons, input$classes2, input$baseTrials2, input$growthRate2)
    df$Curve <- "Curve 2"
    df
  })
  
  # Generate the plot
  output$ciPlot <- renderPlot({
    
    # Combine the two datasets for plotting with ggplot2
    combined_data <- rbind(data1(), data2())
    
    # Dynamic labels for the legend
    chance_label1 <- sprintf("Curve 1 Chance (%.1f%%)", 100 / input$classes1)
    chance_label2 <- sprintf("Curve 2 Chance (%.1f%%)", 100 / input$classes2)
    
    ggplot(combined_data, aes(x = n_neurons, group = Curve)) +
      # CI Ribbons
      geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci, fill = Curve), alpha = 0.3) +
      # Chance Lines
      geom_line(aes(y = chance_level, color = Curve), linetype = "dashed", size = 1) +
      
      # Aesthetics and Formatting
      scale_fill_manual(
        name = "Confidence Interval",
        values = c("Curve 1" = "#3b82f6", "Curve 2" = "#10b981"),
        labels = c("Curve 1 CI", "Curve 2 CI")
      ) +
      scale_color_manual(
        name = "Chance Level",
        values = c("Curve 1" = "#3b82f6", "Curve 2" = "#10b981"),
        labels = c(chance_label1, chance_label2)
      ) +
      coord_cartesian(ylim = c(0, 100), xlim = c(input$minNeurons, input$maxNeurons)) +
      labs(
        title = "Neuron-Dropping Chance CI Simulation",
        x = "Number of Neurons",
        y = "Decoding Accuracy (%)"
      ) +
      theme_minimal(base_size = 16) +
      theme(legend.position = "bottom")
  })
}

# Run the application
shinyApp(ui = ui, server = server)
