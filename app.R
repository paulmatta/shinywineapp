library(shiny)
library(readxl)
library(tidyverse)
library(tsibble)
library(fable)
library(fabletools)
library(feasts)
library(lubridate)

#----------------------------------------------------------
# Load & Prepare Data
#----------------------------------------------------------

wines_raw <- read_excel("AustralianWines.xlsx")

# Month is POSIXct -> convert to yearmonth for modeling
wines_clean <- wines_raw %>%
  mutate(across(where(is.character), ~ suppressWarnings(as.numeric(.)))) %>%
  mutate(Month = yearmonth(Month))  # monthly index

# Long tsibble: one row per Month x Varietal
wines_ts <- wines_clean %>%
  pivot_longer(cols = -Month, names_to = "Varietal", values_to = "Sales") %>%
  as_tsibble(index = Month, key = Varietal)

varietals_available <- unique(wines_ts$Varietal)

# For UI: convert yearmonth -> Date (first of month)
ui_min_date <- min(as.Date(wines_ts$Month))
ui_max_date <- max(as.Date(wines_ts$Month))
train_default <- ui_max_date - months(12)

#----------------------------------------------------------
# UI
#----------------------------------------------------------

ui <- fluidPage(
  
  titlePanel("Australian Wine Sales Forecasting App"),
  
  sidebarLayout(
    sidebarPanel(
      
      selectInput("varietal", "Choose Varietal:",
                  choices = varietals_available,
                  selected = varietals_available[1]),
      
      dateRangeInput("daterange", "Date Range:",
                     start = ui_min_date,
                     end = ui_max_date,
                     min = ui_min_date,
                     max = ui_max_date),
      
      sliderInput("train_end", "Training Window Ends:",
                  min = ui_min_date,
                  max = ui_max_date,
                  value = train_default,
                  step = 31,
                  animate = TRUE),
      
      numericInput("h", "Forecast Horizon (months):",
                   value = 12, min = 1),
      
      width = 3
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Overview Plot", plotOutput("overviewPlot")),
        tabPanel("Model Specs", tableOutput("specTable")),
        tabPanel("Accuracy", tableOutput("accuracyTable")),
        tabPanel("Forecast Plot", plotOutput("fcPlot"))
      )
    )
  )
)

#----------------------------------------------------------
# SERVER
#----------------------------------------------------------

server <- function(input, output, session) {
  
  # Normalize any Date to the 1st of that month, then to yearmonth
  to_yearmonth <- function(date_obj) {
    yearmonth(format(date_obj, "%Y-%m-01"))
  }
  
  filtered_data <- reactive({
    start_ym <- to_yearmonth(input$daterange[1])
    end_ym   <- to_yearmonth(input$daterange[2])
    
    wines_ts %>%
      filter(
        Varietal == input$varietal,
        Month >= start_ym,
        Month <= end_ym
      )
  })
  
  train_data <- reactive({
    train_end_ym <- to_yearmonth(input$train_end)
    
    filtered_data() %>%
      filter(Month <= train_end_ym)
  })
  
  valid_data <- reactive({
    train_end_ym <- to_yearmonth(input$train_end)
    
    filtered_data() %>%
      filter(Month > train_end_ym)
  })
  
  models <- reactive({
    req(nrow(train_data()) > 12)
    
    train_data() %>%
      model(
        TSLM = TSLM(Sales ~ trend() + season()),
        ETS = ETS(Sales),
        ARIMA = ARIMA(Sales)
      )
  })
  
  fc <- reactive({
    models() %>% forecast(h = input$h)
  })
  
  #----------------------------------------------------------
  # OUTPUTS
  #----------------------------------------------------------
  
  output$overviewPlot <- renderPlot({
    req(nrow(filtered_data()) > 0)
    
    filtered_data() %>%
      autoplot(Sales) +
      labs(title = paste("Sales for", input$varietal),
           y = "Sales")
  })
  
  # ---- FIXED: Model specification table ----
  # Drop list columns so renderTable/xtable doesn't choke
  output$specTable <- renderTable({
    m <- models()
    g <- fabletools::glance(m)
    
    g %>%
      dplyr::select(where(function(x) !is.list(x)))
  })
  
  # Accuracy table: training + validation
  output$accuracyTable <- renderTable({
    m <- models()
    
    # Training accuracy on fitted data
    train_acc <- fabletools::accuracy(m)
    
    # Validation accuracy: forecasts vs actuals in filtered range
    valid_acc <- fabletools::accuracy(fc(), filtered_data())
    
    dplyr::bind_rows(
      train_acc %>% dplyr::mutate(Window = "Training"),
      valid_acc %>% dplyr::mutate(Window = "Validation")
    )
  })
  
  output$fcPlot <- renderPlot({
    req(fc())
    fc() %>%
      autoplot(filtered_data(), level = 95) +
      labs(title = paste("Forecast Comparison for", input$varietal),
           y = "Sales")
  })
}

shinyApp(ui = ui, server = server)
