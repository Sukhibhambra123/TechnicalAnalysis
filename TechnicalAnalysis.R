# BDA400 - Technical Analysis Assignment 2
# Stock Market Data Analysis

# Load required packages
library(quantmod)
library(TTR)

# Set working directory
setwd("~/TechnicalAnalysis/Assignment2")

# Read stock symbols from portfolio.txt
symbols <- readLines("portfolio.txt")

# Display stock symbols
print(symbols)
# Function to import stock market data
import_stock_data <- function(symbols) {
  stock_data <- list()
  
  for (symbol in symbols) {
    getSymbols(
      symbol,
      src = "yahoo",
      auto.assign = FALSE
    ) -> stock_data[[symbol]]
  }
  
  return(stock_data)
}

# Import stock data
stocks <- import_stock_data(symbols)

# Display imported stock data
print(head(stocks$AAPL))


# Function to calculate stock statistics
calculate_statistics <- function(stock_data) {
  
  prices <- as.numeric(Ad(stock_data))
  prices <- na.omit(prices)
  
  # Calculate 20-day moving average
  moving_average <- TTR::SMA(Ad(stock_data), n = 20)
  
  # Calculate mean, mode, median and standard deviation
  mean_value <- mean(prices)
  mode_value <- as.numeric(names(sort(table(round(prices, 2)), decreasing = TRUE)[1]))
  median_value <- median(prices)
  standard_deviation <- sd(prices)
  
  return(list(
    moving_average = tail(moving_average, 1),
    mean = mean_value,
    mode = mode_value,
    median = median_value,
    standard_deviation = standard_deviation
  ))
}
# Calculate statistics for Apple stock
apple_stats <- calculate_statistics(stocks$AAPL)

# Display the results
print(apple_stats)

# Calculate statistics for all five stocks
all_stock_stats <- lapply(stocks, calculate_statistics)

# Display statistics for all stocks
print(all_stock_stats)

# Stock price visualization for Apple
chartSeries(
  stocks$AAPL,
  name = "Apple (AAPL) Stock Price",
  theme = chartTheme("white")
)

# Microsoft stock graph
chartSeries(stocks$MSFT, name = "Microsoft Stock Price")

# Amazon stock graph
chartSeries(stocks$AMZN, name = "Amazon Stock Price")

# Tesla stock graph
chartSeries(stocks$TSLA, name = "Tesla Stock Price")

# NVIDIA stock graph
chartSeries(stocks$NVDA, name = "NVIDIA Stock Price")
