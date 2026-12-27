# BDA400 – Assignment 6: Technical Analysis using R (Visualization Phase)

- **Student:** Shambhu
- **Course:** BDA400 – Data Science Tools and Techniques
- **Repository:** https://github.com/Shambhu0201/BDA400_Assignment_6

## Project Description
Interactive R Shiny portfolio and technical analysis dashboard using Yahoo Finance historical stock data (`quantmod`), `ggplot2` chart types (Line, Candlestick, Area), Daily/Weekly/Monthly aggregation, independently toggleable indicators (SMA, RSI, MACD via `TTR`), and SMA crossover Buy/Sell/Hold annotations.

## How to Run
1. Install required packages once in R:
   `install.packages(c("shiny", "ggplot2", "quantmod", "TTR"))`
2. Launch the app from the repository folder:
   `shiny::runApp("app.R")`
