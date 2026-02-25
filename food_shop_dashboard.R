# ============================================================
# 🥗 FoodMart Insight Analysis
# ============================================================

# Load necessary libraries
library(shiny)
library(dplyr)
library(ggplot2)
library(plotly)
library(lubridate)
library(forecast)
library(tidyr)
library(scales)

set.seed(123)

# ------------------------------------------------------------
# 1. Create Sample Data
# ------------------------------------------------------------

# Product details
products <- data.frame(
  Product_ID = 1:12,
  Product_Name = c("Milk", "Cheese", "Butter", "Ice Cream", "Ghee",
                   "Bread", "Cake", "Cookies",
                   "Juice", "Soda",
                   "Carrot", "Tomato"),
  Category = c("Dairy", "Dairy", "Dairy", "Dairy", "Dairy",
               "Bakery", "Bakery", "Bakery",
               "Beverage", "Beverage",
               "Vegetables", "Vegetables"),
  Unit_Price = c(30, 60, 50, 80, 70, 20, 60, 25, 40, 35, 15, 12)
)

# Generate random sales data for one year
dates <- seq(as.Date("2024-01-01"), as.Date("2024-12-31"), by = "day")

sales_data <- data.frame(
  Date = sample(dates, 2000, replace = TRUE),
  Product_ID = sample(products$Product_ID, 2000, replace = TRUE),
  Quantity_Sold = sample(1:50, 2000, replace = TRUE)
)

# Merge product details
sales_data <- sales_data %>%
  left_join(products, by = "Product_ID") %>%
  mutate(
    Total_Amount = Unit_Price * Quantity_Sold,
    Month = month(Date, label = TRUE, abbr = TRUE),
    Day_of_Week = wday(Date, label = TRUE, abbr = TRUE),
    Week = week(Date)
  )

# Inventory info
inventory <- products %>%
  mutate(
    Current_Stock = sample(30:200, nrow(products), replace = TRUE),
    Reorder_Level = 50
  )

# ------------------------------------------------------------
# 2. Shiny App UI
# ------------------------------------------------------------

ui <- fluidPage(
  titlePanel("🥗 FoodMart Insight Analysis"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("category", "Select Category:",
                  choices = c("All", unique(products$Category)), selected = "All"),
      uiOutput("product_ui"),
      uiOutput("quantity_ui"),
      dateRangeInput("dateRange", "Select Date Range:",
                     start = min(sales_data$Date),
                     end = max(sales_data$Date))
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Sales Trend & Forecast", plotlyOutput("salesTrendPlot"), plotlyOutput("forecastPlot")),
        tabPanel("Product Analysis", plotlyOutput("productSalesPlot")),
        tabPanel("Inventory Alert", tableOutput("lowStockTable")),
        tabPanel("Seasonal Heatmap", plotlyOutput("heatmapPlot"))
      )
    )
  )
)

# ------------------------------------------------------------
# 3. Server Logic
# ------------------------------------------------------------

server <- function(input, output, session) {
  
  # Dynamic product dropdown
  output$product_ui <- renderUI({
    if (input$category == "All") {
      prod_choices <- c("All", unique(products$Product_Name))
    } else {
      prod_choices <- c("All", products %>% filter(Category == input$category) %>% pull(Product_Name))
    }
    selectInput("product", "Select Product:", choices = prod_choices, selected = "All")
  })
  
  # Dynamic quantity range
  output$quantity_ui <- renderUI({
    data <- sales_data
    if (input$category != "All") data <- data %>% filter(Category == input$category)
    if (!is.null(input$product) && input$product != "All") data <- data %>% filter(Product_Name == input$product)
    
    min_qty <- ifelse(nrow(data) > 0, min(data$Quantity_Sold, na.rm = TRUE), 0)
    max_qty <- ifelse(nrow(data) > 0, max(data$Quantity_Sold, na.rm = TRUE), 1)
    
    sliderInput("quantityRange", "Units Sold per Transaction:",
                min = min_qty, max = max_qty, value = c(min_qty, max_qty))
  })
  
  # Filtered data based on user input
  filtered_data <- reactive({
    data <- sales_data
    if (input$category != "All") data <- data %>% filter(Category == input$category)
    if (!is.null(input$product) && input$product != "All") data <- data %>% filter(Product_Name == input$product)
    
    data <- data %>%
      filter(Quantity_Sold >= input$quantityRange[1] & Quantity_Sold <= input$quantityRange[2]) %>%
      filter(Date >= input$dateRange[1] & Date <= input$dateRange[2])
    
    data
  })
  
  # Sales Trend Plot
  output$salesTrendPlot <- renderPlotly({
    trend <- filtered_data() %>%
      group_by(Date) %>%
      summarise(Total_Sales = sum(Total_Amount, na.rm = TRUE))
    
    p <- ggplot(trend, aes(x = Date, y = Total_Sales)) +
      geom_line(color = "darkgreen") +
      geom_point() +
      ggtitle("Daily Sales Trend") +
      ylab("Total Sales") + xlab("Date") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Forecast Plot
  output$forecastPlot <- renderPlotly({
    monthly_sales <- filtered_data() %>%
      group_by(Month = floor_date(Date, "month")) %>%
      summarise(Total_Sales = sum(Total_Amount, na.rm = TRUE)) %>%
      arrange(Month)
    
    if (nrow(monthly_sales) < 2) return(NULL)
    
    ts_data <- ts(monthly_sales$Total_Sales,
                  start = c(year(min(monthly_sales$Month)), month(min(monthly_sales$Month))),
                  frequency = 12)
    fit <- auto.arima(ts_data)
    fc <- forecast(fit, h = 6)
    
    fc_df <- data.frame(
      Month = seq(max(monthly_sales$Month) + 1, by = "month", length.out = 6),
      Forecast = as.numeric(fc$mean)
    )
    
    p <- ggplot() +
      geom_line(data = monthly_sales, aes(x = Month, y = Total_Sales), color = "blue") +
      geom_line(data = fc_df, aes(x = Month, y = Forecast), color = "red", linetype = "dashed") +
      ggtitle("Monthly Sales Forecast (Next 6 Months)") +
      ylab("Total Sales") + xlab("Month") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Product Analysis
  output$productSalesPlot <- renderPlotly({
    product_sales <- filtered_data() %>%
      group_by(Product_Name) %>%
      summarise(Total_Sales = sum(Total_Amount, na.rm = TRUE)) %>%
      arrange(desc(Total_Sales)) %>%
      mutate(Top5 = ifelse(row_number() <= 5, "Top 5", "Others"))
    
    p <- ggplot(product_sales, aes(x = reorder(Product_Name, Total_Sales), y = Total_Sales, fill = Top5)) +
      geom_bar(stat = "identity") +
      coord_flip() +
      scale_fill_manual(values = c("Top 5" = "orange", "Others" = "steelblue")) +
      ggtitle("Product Sales Analysis (Top 5 Highlighted)") +
      ylab("Total Sales") + xlab("Product Name") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Inventory Alert Table
  output$lowStockTable <- renderTable({
    inventory %>%
      mutate(Status = ifelse(Current_Stock < Reorder_Level, "🔴 Low Stock", "🟢 Sufficient"))
  })
  
  # Seasonal Heatmap
  output$heatmapPlot <- renderPlotly({
    heatmap_data <- filtered_data() %>%
      group_by(Month, Day_of_Week) %>%
      summarise(Total_Sales = sum(Total_Amount, na.rm = TRUE)) %>%
      ungroup()
    
    if (nrow(heatmap_data) == 0) return(NULL)
    
    heatmap_data$Month <- factor(heatmap_data$Month, levels = month.abb)
    heatmap_data$Day_of_Week <- factor(heatmap_data$Day_of_Week,
                                       levels = c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"))
    
    p <- ggplot(heatmap_data, aes(x = Day_of_Week, y = Month, fill = Total_Sales)) +
      geom_tile(color = "white") +
      scale_fill_gradient(low = "yellow", high = "red", name = "Sales") +
      ggtitle("Sales Heatmap by Day of Week & Month") +
      xlab("Day") + ylab("Month") +
      theme_minimal()
    
    ggplotly(p)
  })
}

# ------------------------------------------------------------
# 4. Run App
# ------------------------------------------------------------

FoodMartInsightAnalysis <- shinyApp(ui = ui, server = server)
FoodMartInsightAnalysis
