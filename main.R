library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)

# Simulate some sales data
set.seed(123)
dates <- seq.Date(from = as.Date("2024-01-01"), 
                  to = as.Date("2024-12-31"), 
                  by = "day")
n_days <- length(dates)

sales_data <- data.frame(
  date = dates,
  region = sample(c("North", "South", "East", "West"), n_days, replace = TRUE),
  product = sample(c("Product A", "Product B", "Product C"), n_days, replace = TRUE),
  sales = round(rnorm(n_days, mean = 5000, sd = 1500), 2),
  units = round(rnorm(n_days, mean = 50, sd = 15))
)

# Define UI
ui <- fluidPage(
  titlePanel("Sales Performance Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      # Filters 
      selectInput("region", 
                  "Select Region:",
                  choices = c("All", unique(sales_data$region)),
                  selected = "All"),
      
      selectInput("product",
                  "Select Product:",
                  choices = c("All", unique(sales_data$product)),
                  selected = "All"),
      
      dateRangeInput("dateRange",
                     "Date Range:",
                     start = min(sales_data$date),
                     end = max(sales_data$date)),
      
      hr(),
      
      helpText("This dashboard shows sales metrics filtered by region and product."),
      helpText("💡 Hover over charts for detailed information!") 
    ),
    
    mainPanel(
      # Key Performance Indicators (KPIs)
      fluidRow(
        column(4, 
               wellPanel(
                 h4("Total Sales"),
                 textOutput("totalSales"),
                 style = "background-color: #e3f2fd;"
               )),
        column(4,
               wellPanel(
                 h4("Total Units"),
                 textOutput("totalUnits"),
                 style = "background-color: #e8f5e9;"
               )),
        column(4,
               wellPanel(
                 h4("Avg Sale Value"),
                 textOutput("avgSale"),
                 style = "background-color: #fff3e0;"
               ))
      ),
      
      # Charts - CHANGED: plotOutput to plotlyOutput
      tabsetPanel(
        tabPanel("Sales Trend", 
                 plotlyOutput("salesTrend", height = "400px")),
        tabPanel("Regional Breakdown",
                 plotlyOutput("regionalChart", height = "400px")),
        tabPanel("Data Table",
                 dataTableOutput("dataTable"))
      )
    )
  )
)

# Define Server
server <- function(input, output) {
  
  # Reactive filtered data
  filtered_data <- reactive({
    data <- sales_data
    
    # Filter by date range
    data <- data %>%
      filter(date >= input$dateRange[1] & date <= input$dateRange[2])
    
    # Filter by region
    if (input$region != "All") {
      data <- data %>% filter(region == input$region)
    }
    
    # Filter by product
    if (input$product != "All") {
      data <- data %>% filter(product == input$product)
    }
    
    return(data)
  })
  
  # KPI Outputs
  output$totalSales <- renderText({
    paste0("$", format(sum(filtered_data()$sales), big.mark = ",", nsmall = 2))
  })
  
  output$totalUnits <- renderText({
    format(sum(filtered_data()$units), big.mark = ",")
  })
  
  output$avgSale <- renderText({
    paste0("$", format(mean(filtered_data()$sales), big.mark = ",", nsmall = 2))
  })
  
  # Sales Trend Chart 
  output$salesTrend <- renderPlotly({
    data <- filtered_data() %>%
      group_by(date) %>%
      summarise(daily_sales = sum(sales), .groups = 'drop')
    
    # Create ggplot
    p <- ggplot(data, aes(x = date, y = daily_sales)) +
      geom_line(color = "#1976d2", size = 1) +
      geom_smooth(method = "loess", se = FALSE, color = "#d32f2f", linetype = "dashed") +
      theme_minimal() +
      labs(title = "Daily Sales Trend",
           x = "Date",
           y = "Sales ($)") +
      theme(plot.title = element_text(size = 16, face = "bold"))
    
    # Convert to plotly for interactivity
    ggplotly(p, tooltip = c("x", "y")) %>%
      layout(
        hovermode = "x unified",
        hoverlabel = list(
          bgcolor = "white",
          font = list(size = 12)
        )
      ) %>%
      config(displayModeBar = TRUE, 
             modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })
  
  # Regional Breakdown Chart 
  output$regionalChart <- renderPlotly({
    data <- filtered_data() %>%
      group_by(region) %>%
      summarise(
        total_sales = sum(sales),
        total_units = sum(units),
        avg_sale = mean(sales),
        .groups = 'drop'
      )
    
    # Create interactive bar chart
    plot_ly(data, 
            x = ~reorder(region, -total_sales), 
            y = ~total_sales,
            type = "bar",
            marker = list(color = c("#66c2a5", "#fc8d62", "#8da0cb", "#e78ac3")),
            text = ~paste0(
              "<b>", region, "</b><br>",
              "Total Sales: $", format(round(total_sales, 2), big.mark = ","), "<br>",
              "Total Units: ", format(total_units, big.mark = ","), "<br>",
              "Avg Sale: $", format(round(avg_sale, 2), big.mark = ",")
            ),
            hoverinfo = "text"
    ) %>%
      layout(
        title = list(text = "Sales by Region", font = list(size = 16, family = "Arial")),
        xaxis = list(title = "Region"),
        yaxis = list(title = "Total Sales ($)"),
        hoverlabel = list(
          bgcolor = "white",
          font = list(size = 12)
        ),
        showlegend = FALSE
      ) %>%
      config(displayModeBar = TRUE,
             modeBarButtonsToRemove = c("lasso2d", "select2d"))
  })
  
  # Data Table
  output$dataTable <- renderDataTable({
    filtered_data() %>%
      select(date, region, product, sales, units) %>%
      arrange(desc(date))
  })
}

# Run the application
shinyApp(ui = ui, server = server)