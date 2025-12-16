library(shiny)
library(ggplot2)

ui <- fluidPage(
  
  titlePanel("Systematic Sampling: Experimental Design for Population Mean"),
  
  sidebarLayout(
    sidebarPanel(
      
      numericInput("N", "Population Size (N)",
                   value = 500, min = 10),
      
      numericInput("S2", "Population Variance (σ²)",
                   value = 225, min = 1),
      
      numericInput("B", "Permissible Sampling Bias (B)",
                   value = 1.5, min = 0.1),
      
      actionButton("design", "Generate Design")
    ),
    
    mainPanel(
      tabsetPanel(
        
        tabPanel(
          "Required Sample Size",
          plotOutput("nPlot", height = "350px"),
          tableOutput("nTable")
        ),
        
        tabPanel(
          "Design of the Experiment",
          plotOutput("designPlot", height = "450px")
        )
      )
    )
  )
)

server <- function(input, output) {
  
  results <- eventReactive(input$design, {
    
    N <- input$N
    S2 <- input$S2
    B <- input$B
    
    # Required sample size (systematic ≈ SRSWOR)
    n <- S2 / B^2
    
    # Sampling interval
    k <- floor(N / n)
    
    # Selected units
    sample_units <- seq(1, N, by = k)
    
    list(
      n = ceiling(n),
      k = k,
      sample_units = sample_units
    )
  })
  
  output$nTable <- renderTable({
    req(results())
    
    data.frame(
      Quantity = c("Required Sample Size (n)", "Sampling Interval (k)"),
      Value = c(results()$n, results()$k)
    )
  })
  
  output$nPlot <- renderPlot({
    req(results())
    
    df <- data.frame(
      Method = "Systematic Sampling",
      SampleSize = results()$n
    )
    
    ggplot(df, aes(Method, SampleSize, fill = Method)) +
      geom_col() +
      labs(title = "Required Sample Size for Population Mean",
           y = "Sample Size", x = "") +
      theme_minimal() +
      theme(legend.position = "none")
  })
  
  output$designPlot <- renderPlot({
    req(results())
    
    df <- data.frame(
      Unit = 1:input$N,
      Selected = ifelse(1:input$N %in% results()$sample_units,
                        "Selected", "Not Selected")
    )
    
    ggplot(df, aes(Unit, Selected)) +
      geom_point(size = 3) +
      scale_y_discrete(limits = c("Not Selected", "Selected")) +
      labs(title = "Design of the Experiment: Systematic Sampling",
           x = "Population Units",
           y = "") +
      theme_minimal()
  })
}

shinyApp(ui, server)
