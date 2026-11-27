# Assignment 2 - Technical Analysis Using R
# Section 5: Importing Stock Data

library(quantmod)
library(TTR)

load_stock_data <- function(
    portfolio_file = "Assignment02/portfolio.txt",
    start_date = "2025-01-01",
    end_date = Sys.Date()) {
  
  symbols <- readLines(portfolio_file)
  stock_data <- list()
  
  for (symbol in symbols) {
    
    data <- getSymbols(
      symbol,
      src = "yahoo",
      from = start_date,
      to = end_date,
      auto.assign = FALSE
    )
    
    stock_data[[symbol]] <- data.frame(
      Date = as.Date(index(data)),
      Open = as.numeric(Op(data)),
      High = as.numeric(Hi(data)),
      Low = as.numeric(Lo(data)),
      Close = as.numeric(Cl(data)),
      Volume = as.numeric(Vo(data)),
      Adjusted = as.numeric(Ad(data))
    )
  }
  
  return(stock_data)
}

# Section 6: Statistical Analysis

calculate_statistics <- function(data, n = 20) {
  
  prices <- data$Close
  
  # Calculate statistical mode
  unique_prices <- unique(prices)
  frequencies <- tabulate(match(prices, unique_prices))
  mode_price <- unique_prices[frequencies == max(frequencies)]
  
  # Calculate descriptive statistics
  statistics <- list(
    Mean = mean(prices),
    Mode = mode_price,
    Median = median(prices),
    Standard_Deviation = sd(prices),
    Moving_Average = SMA(prices, n = n)
  )
  
  return(statistics)
}

# Section 7: Output Display Utilities

display_statistics <- function(symbol, statistics) {
  
  cat("\nStock:", symbol, "\n")
  cat("------------------------------\n")
  cat("Mean:", round(statistics$Mean, 2), "\n")
  cat("Mode:", round(statistics$Mode, 2), "\n")
  cat("Median:", round(statistics$Median, 2), "\n")
  cat("Standard Deviation:",
      round(statistics$Standard_Deviation, 2), "\n")
  cat("Latest Moving Average:",
      round(tail(statistics$Moving_Average, 1), 2), "\n")
}

plot_stock_analysis <- function(symbol, data, statistics) {
  
  plot(data$Date, data$Close,
       type = "l",
       col = "blue",
       lwd = 2,
       main = paste(symbol, "- Stock Price Analysis"),
       xlab = "Date",
       ylab = "Price (USD)")
  
  lines(data$Date, statistics$Moving_Average,
        col = "red",
        lwd = 2)
  
  legend("topleft",
         legend = c("Closing Price", "20-Day SMA"),
         col = c("blue", "red"),
         lty = 1,
         lwd = 2,
         cex = 0.8,
         bty = "n",
         y.intersp = 1,
         seg.len = 0.3)
  
  grid()
}