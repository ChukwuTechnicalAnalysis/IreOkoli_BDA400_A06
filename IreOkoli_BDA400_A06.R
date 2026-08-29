# Chukwuemeka Ire Okoli
# BDA400 - Assignment 6
# Technical Analysis using R - Visualization Phase

library(shiny)
library(ggplot2)
library(quantmod)

stock_symbol <- "AAPL"

start_date <- "2024-01-01"

end_date <- "2024-12-31"

stock_data <- getSymbols(
  stock_symbol,
  src = "yahoo",
  from = start_date,
  to = end_date,
  auto.assign = FALSE
)

stock_data$MA20 <- SMA(Cl(stock_data), n = 20)

stock_data$MA50 <- SMA(Cl(stock_data), n = 50)

stock_data$Signal <- ifelse(
  stock_data$MA20 > stock_data$MA50,
  "Buy",
  "Sell"
)

stock_data$RSI14 <- RSI(Cl(stock_data), n = 14)

ui <- fluidPage(
  
 titlePanel("Stock Portfolio Dashboard") ,
  
  dateRangeInput(
    "date_range",
    "Select Date Range:",
    start = "2024-01-01",
    end = "2024-12-31"
  ) ,
  selectInput(
    "time_frame",
    "Select Time Frame:",
    choices = c("Daily", "Weekly", "Monthly")
  ),
 
 checkboxGroupInput(
   "technical_indicators",
   "Technical Indicators:",
   choices = c("Moving Averages", "RSI", "MACD")
 ),
 
 plotOutput("stock_chart")
)

server <- function(input, output) {
  
  output$stock_chart <- renderPlot({
    
    filtered_data <- stock_data[
      index(stock_data) >= input$date_range[1] &
        index(stock_data) <= input$date_range[2]
    ]
    
    plot(Cl(filtered_data), main = "AAPL Stock Price")
    
    if("Moving Averages" %in% input$technical_indicators) {
      lines(filtered_data$MA20, col = "blue", lwd = 2)
    }
    
    
  })
  
}

shinyApp(ui, server)
