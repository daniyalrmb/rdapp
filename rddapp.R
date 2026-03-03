# Load libraries
library(shiny)
library(rdrobust)
library(dplyr)
library(haven)

# Load data
your_data <- read_dta("auction_blockgroups.dta")
your_data <- as.data.frame(your_data)

cutoff_log <- log(35000)

ui <- fluidPage(
  
  titlePanel("FCC Auction 901 RD Explorer"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(
        "coverage_type",
        "Coverage Type:",
        choices = c("g3", "g4")
      ),
      
      selectInput(
        "year",
        "Year:",
        choices = sort(unique(your_data$year))
      ),
      
      numericInput(
        "poly",
        "Polynomial Order:",
        value = 1,
        min = 1,
        max = 3,
        step = 1
      ),
      
      selectInput(
        "bw_method",
        "Bandwidth Method:",
        choices = c("mserd", "cerrd")
      )
      
    ),
    
    mainPanel(
      verbatimTextOutput("debugInfo"),
      br(),
      plotOutput("rdPlot"),
      br(),
      tableOutput("rdTable")
    )
  )
)

server <- function(input, output) {
  
  # Filter data by year
  filtered_data <- reactive({
    your_data %>%
      filter(year == input$year)
  })
  
  # Debug information
  output$debugInfo <- renderPrint({
    df <- filtered_data()
    
    cat("Total observations:", nrow(df), "\n")
    cat("Below cutoff:",
        sum(df$lnrun_noise < cutoff_log, na.rm = TRUE), "\n")
    cat("Above cutoff:",
        sum(df$lnrun_noise >= cutoff_log, na.rm = TRUE), "\n")
  })
  
  # RD estimation
  rd_result <- reactive({
    
    df <- filtered_data()
    
    # Remove missing values
    df <- df %>%
      filter(!is.na(lnrun_noise),
             !is.na(.data[[input$coverage_type]]))
    
    # Require data on both sides
    if (sum(df$lnrun_noise < cutoff_log) == 0 ||
        sum(df$lnrun_noise >= cutoff_log) == 0) {
      return(NULL)
    }
    
    tryCatch({
      
      rdrobust(
        y = df[[input$coverage_type]],
        x = df$lnrun_noise,
        c = cutoff_log,
        p = input$poly,
        bwselect = input$bw_method
      )
      
    }, error = function(e) {
      return(NULL)
    })
  })
  
  # Plot using rdplot inside renderPlot
  output$rdPlot <- renderPlot({
    
    df <- filtered_data()
    
    # Remove NAs
    df <- df %>%
      filter(!is.na(lnrun_noise),
             !is.na(.data[[input$coverage_type]]))
    
    req(nrow(df) > 0)  # make sure we have data
    
    rdplot(
      y = df[[input$coverage_type]],
      x = df$lnrun_noise,
      c = cutoff_log,
      p = input$poly,
      binselect = "es"
    )
    
  })
  
  # Table
  output$rdTable <- renderTable({
    
    rd <- rd_result()
    req(rd)
    
    t_stat <- rd$coef[1] / rd$se[1]               # t-statistic
    p_value <- 2 * (1 - pnorm(abs(t_stat)))       # two-sided p-value
    
    data.frame(
      Estimate = rd$coef[1],
      Std_Error = rd$se[1],
      CI_Lower = rd$ci[1,1],
      CI_Upper = rd$ci[1,2],
      P_Value = p_value
    )
  })
  
}

shinyApp(ui = ui, server = server)