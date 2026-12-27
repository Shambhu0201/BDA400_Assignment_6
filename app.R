# BDA400 - Data Science Tools and Techniques
# Assignment 6: Technical Analysis using R, Visualization Phase
# File: app.R
#
# Install once in the R console:
# install.packages(c("shiny", "ggplot2", "quantmod", "TTR", "zoo"))
# Open this file in RStudio and click Run App.

# TASK 1: Data collection and setup (packages and Yahoo Finance data)
library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)

# Validate the Yahoo Finance ticker entered by the user.
validate_ticker <- function(symbol) {
  symbol <- toupper(trimws(symbol))
  if (!nzchar(symbol) || !grepl("^[A-Z0-9.^=-]{1,15}$", symbol)) {
    stop("Invalid ticker. Enter a Yahoo Finance symbol such as AAPL or MSFT.")
  }
  symbol
}

# Fetch enough warm-up observations for the longest selected SMA.
# More calendar days are required for weekly and monthly observations.
calculate_warmup_days <- function(timeframe, long_n) {
  required_bars <- max(as.integer(long_n) + 20L, 100L)
  days_per_bar <- switch(
    timeframe,
    Daily = 2.5,
    Weekly = 8,
    Monthly = 32,
    stop("Unsupported timeframe.")
  )
  as.integer(ceiling(required_bars * days_per_bar))
}

fetch_yahoo_stock_data <- function(symbol, start_date, end_date,
                                   timeframe, long_n) {
  symbol <- validate_ticker(symbol)
  start_date <- as.Date(start_date)
  end_date <- as.Date(end_date)

  if (is.na(start_date) || is.na(end_date) || start_date >= end_date) {
    stop("Choose a valid date range. The start date must be before the end date.")
  }

  warmup_start <- start_date - calculate_warmup_days(timeframe, long_n)

  raw <- tryCatch(
    suppressWarnings(quantmod::getSymbols(
      Symbols = symbol,
      src = "yahoo",
      from = warmup_start,
      to = end_date + 1,
      auto.assign = FALSE
    )),
    error = function(e) {
      stop("Yahoo Finance data retrieval failed: ", conditionMessage(e))
    }
  )

  required <- paste0(symbol, c(".Open", ".High", ".Low", ".Close"))
  if (is.null(raw) || NROW(raw) == 0 || !all(required %in% colnames(raw))) {
    stop("No usable OHLC data was returned for ticker ", symbol, ".")
  }

  ohlc <- raw[, required, drop = FALSE]
  colnames(ohlc) <- c("Open", "High", "Low", "Close")
  ohlc <- ohlc[stats::complete.cases(as.matrix(ohlc)), ]

  if (NROW(ohlc) < 2) {
    stop("Not enough complete price observations were returned.")
  }

  list(data = ohlc, symbol = symbol,
       start_date = start_date, end_date = end_date)
}

# TASK 2: Visualizing stock data (time frames, widgets and chart types)
# Convert daily OHLC observations to the selected timeframe.
aggregate_timeframe <- function(ohlc, timeframe) {
  result <- switch(
    timeframe,
    Daily = ohlc,
    Weekly = xts::to.weekly(
      ohlc, indexAt = "endof", drop.time = TRUE, name = "OHLC"
    ),
    Monthly = xts::to.monthly(
      ohlc, indexAt = "lastof", drop.time = TRUE, name = "OHLC"
    ),
    stop("Unsupported timeframe.")
  )

  if (NCOL(result) != 4) stop("OHLC aggregation did not return four columns.")
  colnames(result) <- c("Open", "High", "Low", "Close")
  result
}

# TASKS 3 and 4: Indicator values and trading rules.
# Buy when the short SMA crosses above the long SMA, Sell when it crosses
# below, otherwise Hold.
# Calculate SMA, RSI, MACD and genuine crossover signals.
compute_indicators_and_signals <- function(ohlc, short_n, long_n,
                                           start_date, end_date) {
  short_n <- as.integer(short_n)
  long_n <- as.integer(long_n)

  if (is.na(short_n) || is.na(long_n) ||
      short_n < 2 || long_n <= short_n) {
    stop("Short SMA must be at least 2 and less than the Long SMA.")
  }

  close <- as.numeric(ohlc[, "Close"])
  open <- as.numeric(ohlc[, "Open"])
  dates <- as.Date(zoo::index(ohlc))

  sma_short <- TTR::SMA(close, n = short_n)
  sma_long <- TTR::SMA(close, n = long_n)
  rsi <- TTR::RSI(close, n = 14)

  macd_result <- TTR::MACD(
    close, nFast = 12, nSlow = 26, nSig = 9, maType = "EMA"
  )
  macd_line <- as.numeric(macd_result[, "macd"])
  macd_signal <- as.numeric(macd_result[, "signal"])

  signal <- rep("Hold", length(close))
  if (length(close) >= 2) {
    for (i in 2:length(close)) {
      valid <- !any(is.na(c(
        sma_short[i - 1], sma_long[i - 1], sma_short[i], sma_long[i]
      )))
      if (valid) {
        if (sma_short[i - 1] <= sma_long[i - 1] &&
            sma_short[i] > sma_long[i]) {
          signal[i] <- "Buy"
        } else if (sma_short[i - 1] >= sma_long[i - 1] &&
                   sma_short[i] < sma_long[i]) {
          signal[i] <- "Sell"
        }
      }
    }
  }

  df <- data.frame(
    Date = dates,
    Open = open,
    High = as.numeric(ohlc[, "High"]),
    Low = as.numeric(ohlc[, "Low"]),
    Close = close,
    SMA_Short = as.numeric(sma_short),
    SMA_Long = as.numeric(sma_long),
    RSI_14 = as.numeric(rsi),
    MACD = macd_line,
    MACD_Signal = macd_signal,
    MACD_Hist = macd_line - macd_signal,
    Signal = signal,
    Direction = ifelse(close >= open, "Up", "Down")
  )

  # Indicators are calculated before filtering, so warm-up data is retained
  # for calculations but not displayed outside the user's chosen date range.
  df <- df[df$Date >= as.Date(start_date) &
             df$Date <= as.Date(end_date), , drop = FALSE]
  if (nrow(df) == 0) stop("No observations fall inside the selected date range.")
  df
}

# ------------------------------- Shiny UI ------------------------------------

ui <- fluidPage(
  titlePanel("BDA400 Portfolio & Technical Analysis Dashboard"),
  sidebarLayout(
    sidebarPanel(
      textInput("stock_symbol", "Stock Symbol (Yahoo Finance):", "AAPL"),
      dateRangeInput(
        "date_range", "Select Date Range:",
        start = "2023-01-01", end = "2023-07-01",
        format = "yyyy-mm-dd"
      ),
      selectInput(
        "time_frame", "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly"), selected = "Daily"
      ),
      selectInput(
        "chart_type", "Select Chart Type:",
        choices = c("Line", "Candlestick", "Area"), selected = "Line"
      ),
      tags$hr(),
      h4("Technical Indicators (Task 3)"),
      checkboxInput("show_ma", "Moving Averages (SMA)", TRUE),
      checkboxInput("show_rsi", "Relative Strength Index (RSI 14)", FALSE),
      checkboxInput("show_macd", "MACD (12, 26, 9)", FALSE),
      tags$hr(),
      h4("Trading Signal Annotations (Task 4)"),
      numericInput("sma_short_n", "Short SMA Window:", 20, min = 2, max = 100),
      numericInput("sma_long_n", "Long SMA Window:", 50, min = 5, max = 250),
      checkboxInput("show_hold_labels", "Show Hold Labels", FALSE),
      actionButton("refresh_btn", "Update Dashboard", class = "btn-primary")
    ),
    mainPanel(
      uiOutput("status_banner"),
      plotOutput("price_chart", height = "430px"),
      conditionalPanel(
        "input.show_rsi == true",
        plotOutput("rsi_chart", height = "180px")
      ),
      conditionalPanel(
        "input.show_macd == true",
        plotOutput("macd_chart", height = "200px")
      ),
      tags$hr(),
      h4("Detected Crossover Signals (Buy / Sell)"),
      tableOutput("signals_table")
    )
  )
)

# ------------------------------ Shiny server ---------------------------------

server <- function(input, output, session) {
  market_payload <- eventReactive(input$refresh_btn, {
    req(input$stock_symbol, input$date_range)
    short_n <- as.integer(input$sma_short_n)
    long_n <- as.integer(input$sma_long_n)

    validate(
      need(!is.na(short_n) && !is.na(long_n) &&
             short_n >= 2 && long_n > short_n,
           "Short SMA must be at least 2 and less than Long SMA."),
      need(length(input$date_range) == 2 &&
             !any(is.na(as.Date(input$date_range))),
           "Select a valid start and end date.")
    )

    fetched <- fetch_yahoo_stock_data(
      input$stock_symbol, input$date_range[1], input$date_range[2],
      input$time_frame, long_n
    )
    aggregated <- aggregate_timeframe(fetched$data, input$time_frame)
    df <- compute_indicators_and_signals(
      aggregated, short_n, long_n, fetched$start_date, fetched$end_date
    )

    list(
      symbol = fetched$symbol,
      timeframe = input$time_frame,
      short_n = short_n,
      long_n = long_n,
      df = df
    )
  }, ignoreNULL = FALSE)

  output$status_banner <- renderUI({
    x <- market_payload()
    buys <- sum(x$df$Signal == "Buy", na.rm = TRUE)
    sells <- sum(x$df$Signal == "Sell", na.rm = TRUE)
    wellPanel(
      strong(paste("Ticker:", x$symbol)),
      paste0(" | Timeframe: ", x$timeframe),
      paste0(" | Rows: ", nrow(x$df)),
      paste0(" | Buy Crossovers: ", buys),
      paste0(" | Sell Crossovers: ", sells)
    )
  })

  output$price_chart <- renderPlot({
    x <- market_payload()
    df <- x$df
    p <- ggplot(df, aes(x = Date))

    if (identical(input$chart_type, "Line")) {
      p <- p + geom_line(aes(y = Close), color = "#1f4e78",
                         linewidth = 0.9, na.rm = TRUE)
    } else if (identical(input$chart_type, "Area")) {
      p <- p +
        geom_area(aes(y = Close), fill = "#6baed6",
                  alpha = 0.35, na.rm = TRUE) +
        geom_line(aes(y = Close), color = "#1f4e78",
                  linewidth = 0.8, na.rm = TRUE)
    } else if (identical(input$chart_type, "Candlestick")) {
      # Candle width follows the selected interval (daily/weekly/monthly).
      candle_width <- if (nrow(df) > 1) {
        max(1, median(as.numeric(diff(df$Date)), na.rm = TRUE) * 0.65)
      } else {
        1
      }
      p <- p +
        geom_segment(
          aes(x = Date, xend = Date, y = Low, yend = High),
          color = "#333333", linewidth = 0.4, na.rm = TRUE
        ) +
        geom_rect(
          aes(
            xmin = Date - candle_width / 2,
            xmax = Date + candle_width / 2,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Direction
          ),
          color = "#333333", alpha = 0.85, na.rm = TRUE
        ) +
        scale_fill_manual(values = c(Up = "#2ca02c", Down = "#d62728"))
    }

    # TASK 3: Overlay moving averages (switched on/off by checkbox).
    # RSI and MACD are drawn in their own panels below the price chart.
    if (isTRUE(input$show_ma)) {
      p <- p +
        geom_line(
          aes(y = SMA_Short, color = paste0("SMA ", x$short_n)),
          linewidth = 0.8, na.rm = TRUE
        ) +
        geom_line(
          aes(y = SMA_Long, color = paste0("SMA ", x$long_n)),
          linewidth = 0.8, linetype = "dashed", na.rm = TRUE
        ) +
        scale_color_manual(
          name = "Moving Averages",
          values = setNames(
            c("#ff7f0e", "#9467bd"),
            c(paste0("SMA ", x$short_n), paste0("SMA ", x$long_n))
          )
        )
    }

    # TASK 4: Annotate Buy, Sell and Hold signals on the chart.
    events <- df[df$Signal %in% c("Buy", "Sell"), , drop = FALSE]
    if (nrow(events) > 0) {
      p <- p +
        geom_point(
          data = events,
          aes(x = Date, y = Close, shape = Signal),
          size = 3.5, color = "#111111"
        ) +
        scale_shape_manual(values = c(Buy = 24, Sell = 25)) +
        geom_text(
          data = events,
          aes(
            x = Date, y = Close, label = Signal,
            vjust = ifelse(Signal == "Buy", 1.8, -1.0)
          ),
          size = 3.2, fontface = "bold", color = "#111111",
          check_overlap = TRUE
        )
    }

    if (isTRUE(input$show_hold_labels)) {
      holds <- df[df$Signal == "Hold", , drop = FALSE]
      if (nrow(holds) > 0) {
        p <- p + geom_text(
          data = holds, aes(x = Date, y = Low, label = "H"),
          vjust = 1.2, size = 2.2, color = "#7f7f7f",
          check_overlap = TRUE
        )
      }
    }

    p + labs(
      title = paste0(x$symbol, " - ", input$chart_type,
                     " Chart (", x$timeframe, ")"),
      x = "Date", y = "Price (USD)"
    ) + theme_minimal()
  })

  output$rsi_chart <- renderPlot({
    req(isTRUE(input$show_rsi))
    df <- market_payload()$df
    ggplot(df, aes(x = Date, y = RSI_14)) +
      geom_hline(yintercept = 70, linetype = "dashed", color = "#d62728") +
      geom_hline(yintercept = 30, linetype = "dashed", color = "#2ca02c") +
      geom_line(color = "#2b5c8f", linewidth = 0.8, na.rm = TRUE) +
      coord_cartesian(ylim = c(0, 100)) +
      labs(title = "RSI (14)", x = "Date", y = "RSI") +
      theme_minimal()
  })

  output$macd_chart <- renderPlot({
    req(isTRUE(input$show_macd))
    df <- market_payload()$df
    ggplot(df, aes(x = Date)) +
      geom_col(aes(y = MACD_Hist), fill = "#b0bec5",
               alpha = 0.7, na.rm = TRUE) +
      geom_line(aes(y = MACD, color = "MACD"),
                linewidth = 0.8, na.rm = TRUE) +
      geom_line(aes(y = MACD_Signal, color = "Signal"),
                linewidth = 0.8, linetype = "dashed", na.rm = TRUE) +
      scale_color_manual(
        name = NULL,
        values = c(MACD = "#1f77b4", Signal = "#ff7f0e")
      ) +
      labs(title = "MACD (12, 26, 9)", x = "Date", y = "Value") +
      theme_minimal()
  })

  output$signals_table <- renderTable({
    df <- market_payload()$df
    events <- df[
      df$Signal %in% c("Buy", "Sell"),
      c("Date", "Signal", "Close", "SMA_Short", "SMA_Long"),
      drop = FALSE
    ]
    if (nrow(events) == 0) {
      return(data.frame(
        Message = "No Buy/Sell crossovers occurred in this date range."
      ))
    }
    events$Date <- as.character(events$Date)
    events
  }, digits = 2)
}

shinyApp(ui = ui, server = server)
