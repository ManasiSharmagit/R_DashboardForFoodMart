# 🥗 FoodMart Insight Analysis (Shiny Dashboard)

## 📌 Project Overview
FoodMart Insight Analysis is an interactive data analytics dashboard built using R and Shiny.  
It provides sales insights, forecasting, product performance analysis, and inventory alerts for a retail food store.

---

## 🚀 Features

- 📈 Daily Sales Trend Visualization
- 🔮 6-Month Sales Forecast using ARIMA
- 🏆 Top 5 Product Performance Analysis
- 📦 Inventory Reorder Alerts
- 🔥 Seasonal Sales Heatmap (Month vs Day)

---

## 🛠 Tech Stack

- R
- Shiny
- dplyr
- ggplot2
- plotly
- forecast
- lubridate
- tidyr

---

## 📊 Key Functionalities

### 1️⃣ Sales Trend & Forecast
- Dynamic filtering by category, product, date range
- Monthly forecasting using Auto ARIMA

### 2️⃣ Product Analysis
- Top 5 products highlighted
- Sales-based ranking

### 3️⃣ Inventory Monitoring
- Low stock detection system
- Reorder level comparison

### 4️⃣ Seasonal Pattern Detection
- Heatmap visualization
- Identifies peak selling periods

---

## ▶️ How to Run the App

```r
library(shiny)
runApp("app.R")