# ==============================================================================
# BDA400 - Data Science Tools and Techniques
# Assignment 6: Technical Analysis using R, Visualization Phase
# File: app.R
#
# One-time package installation (run manually in R console, not inside app):
# install.packages(c("shiny", "ggplot2", "quantmod", "TTR"))
# ==============================================================================

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)

# ------------------------------------------------------------------------------
# Helper Functions (Data Validation, Aggregation, Indicators, Signals)
# ------------------------------------------------------------------------------

validate_ticker <- function(symbol) {
  cleaned <- toupper(trimws(symbol))
  if (!nzchar(cleaned) || !grepl("^[A-Z0-9.\\-^=]{1,15}$", cleaned)) {
    stop("Invalid stock symbol. Use a valid Yahoo Finance ticker (e.g., AAPL, MSFT).")
  }
  cleaned
}

fetch_yahoo_stock_data <- function(symbol, start_date, end_date) {
  symbol <- validate_ticker(symbol)
  start_date <- as.Date(start_date)
  end_date <- as.Date(end_date)

  if (is.na(start_date) || is.na(end_date)) {
    stop("Invalid start or end date.")
  }
  if (start_date >= end_date) {
    stop("Start date must be earlier than end date.")
  }

  # Fetch extra history before start_date so 50-period MA, RSI, and MACD
  # have valid values at the beginning of the requested window.
  warmup_start <- start_date - 180

  raw_xts <- tryCatch(
    suppressWarnings(
      quantmod::getSymbols(
        Symbols = symbol,
        src = "yahoo",
        from = warmup_start,
        to = end_date + 1,
        auto.assign = FALSE
      )
    ),
    error = function(e) {
      stop(paste("Failed to retrieve data from Yahoo Finance:", conditionMessage(e)))
    }
  )

  if (is.null(raw_xts) || nrow(raw_xts) == 0) {
    stop(paste("No historical data returned for ticker:", symbol))
  }

  req_cols <- c(
    paste0(symbol, ".Open"),
    paste0(symbol, ".High"),
    paste0(symbol, ".Low"),
    paste0(symbol, ".Close")
  )
  if (!all(req_cols %in% colnames(raw_xts))) {
    stop("Returned Yahoo Finance data is missing required OHLC columns.")
  }

  ohlc <- raw_xts[, req_cols]
  colnames(ohlc) <- c("Open", "High", "Low", "Close")
  ohlc <- ohlc[stats::complete.cases(as.matrix(ohlc)), ]

  if (nrow(ohlc) < 2) {
    stop("Insufficient complete observations returned for technical analysis.")
  }

  list(data = ohlc, start_date = start_date, end_date = end_date, symbol = symbol)
}

aggregate_timeframe <- function(ohlc_xts, timeframe) {
  out <- switch(
    timeframe,
    "Daily" = ohlc_xts,
    "Weekly" = quantmod::to.weekly(ohlc_xts, indexAt = "lastof", drop.time = TRUE, name = "OHLC"),
    "Monthly" = quantmod::to.monthly(ohlc_xts, indexAt = "lastof", drop.time = TRUE, name = "OHLC"),
    stop("Unsupported time frame selected.")
  )

  if (!identical(timeframe, "Daily")) {
    colnames(out) <- c("Open", "High", "Low", "Close")
  }
  out
}

compute_indicators_and_signals <- function(ohlc_xts, short_n = 20, long_n = 50,
                                           start_date = NULL, end_date = NULL) {
  close_vec <- as.numeric(ohlc_xts$Close)
  dates <- as.Date(zoo::index(ohlc_xts))

  sma_short <- TTR::SMA(close_vec, n = short_n)
  sma_long  <- TTR::SMA(close_vec, n = long_n)
  rsi_14    <- TTR::RSI(close_vec, n = 14)

  macd_mat  <- TTR::MACD(close_vec, nFast = 12, nSlow = 26, nSig = 9, maType = "EMA")
  macd_line <- as.numeric(macd_mat[, "macd"])
  macd_sig  <- as.numeric(macd_mat[, "signal"])
  macd_hist <- macd_line - macd_sig

  # True Moving Average Crossover detection (avoids treating ongoing regime as new signal)
  n <- length(close_vec)
  signals <- rep("Hold", n)

  for (i in seq_len(n)) {
    if (i == 1 || is.na(sma_short[i]) || is.na(sma_long[i]) ||
        is.na(sma_short[i - 1]) || is.na(sma_long[i - 1])) {
      signals[i] <- "Hold"
    } else if (sma_short[i - 1] <= sma_long[i - 1] && sma_short[i] > sma_long[i]) {
      signals[i] <- "Buy"
    } else if (sma_short[i - 1] >= sma_long[i - 1] && sma_short[i] < sma_long[i]) {
      signals[i] <- "Sell"
    } else {
      signals[i] <- "Hold"
    }
  }

  df <- data.frame(
    Date = dates,
    Open = as.numeric(ohlc_xts$Open),
    High = as.numeric(ohlc_xts$High),
    Low = as.numeric(ohlc_xts$Low),
    Close = close_vec,
    SMA_Short = sma_short,
    SMA_Long = sma_long,
    RSI_14 = rsi_14,
    MACD = macd_line,
    MACD_Signal = macd_sig,
    MACD_Hist = macd_hist,
    Signal = signals,
    Direction = ifelse(as.numeric(ohlc_xts$Close) >= as.numeric(ohlc_xts$Open), "Up", "Down"),
    stringsAsFactors = FALSE
  )

  if (!is.null(start_date) && !is.null(end_date)) {
    df <- df[df$Date >= as.Date(start_date) & df$Date <= as.Date(end_date), , drop = FALSE]
  }

  if (nrow(df) == 0) {
    stop("No observations remain inside the selected date range.")
  }

  df
}

# ------------------------------------------------------------------------------
# TASK 2: Shiny UI Component
# ------------------------------------------------------------------------------

ui <- fluidPage(
  titlePanel("BDA400 Portfolio & Technical Analysis Dashboard (R Shiny)"),
  sidebarLayout(
    sidebarPanel(
      textInput("stock_symbol", "Stock Symbol (Yahoo Finance):", value = "AAPL"),
      dateRangeInput(
        "date_range",
        "Select Date Range:",
        start = "2023-01-01",
        end = "2023-07-01"
      ),
      selectInput(
        "time_frame",
        "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),
      selectInput(
        "chart_type",
        "Select Chart Type:",
        choices = c("Line", "Candlestick", "Area"),
        selected = "Line"
      ),
      hr(),
      h4("Technical Indicators (Task 3)"),
      checkboxInput("show_ma", "Moving Averages (SMA 20 / SMA 50)", value = TRUE),
      checkboxInput("show_rsi", "Relative Strength Index (RSI 14)", value = FALSE),
      checkboxInput("show_macd", "MACD (12, 26, 9)", value = FALSE),
      hr(),
      h4("Trading Signal Annotations (Task 4)"),
      numericInput("sma_short_n", "Short SMA Window:", value = 20, min = 2, max = 100, step = 1),
      numericInput("sma_long_n", "Long SMA Window:", value = 50, min = 5, max = 250, step = 1),
      checkboxInput("show_hold_labels", "Show 'Hold' Labels (Not Recommended)", value = FALSE),
      actionButton("refresh_btn", "Update Dashboard", class = "btn-primary")
    ),
    mainPanel(
      uiOutput("status_banner"),
      plotOutput("price_chart", height = "430px"),
      conditionalPanel(
        condition = "input.show_rsi == true",
        plotOutput("rsi_chart", height = "180px")
      ),
      conditionalPanel(
        condition = "input.show_macd == true",
        plotOutput("macd_chart", height = "200px")
      ),
      hr(),
      h4("Detected Crossover Signals (Buy / Sell)"),
      tableOutput("signals_table")
    )
  )
)

# ------------------------------------------------------------------------------
# TASK 1, 3 & 4: Shiny Server Component
# ------------------------------------------------------------------------------

server <- function(input, output, session) {
  market_payload <- eventReactive(input$refresh_btn, {
    req(input$stock_symbol, input$date_range)
    short_n <- as.integer(input$sma_short_n)
    long_n  <- as.integer(input$sma_long_n)

    validate(
      need(!is.na(short_n) && !is.na(long_n) && short_n >= 2 && long_n > short_n,
           "Short SMA period must be >= 2 and strictly less than Long SMA period.")
    )

    fetched <- fetch_yahoo_stock_data(
      symbol = input$stock_symbol,
      start_date = input$date_range[1],
      end_date = input$date_range[2]
    )

    agg_xts <- aggregate_timeframe(fetched$data, input$time_frame)

    df <- compute_indicators_and_signals(
      ohlc_xts = agg_xts,
      short_n = short_n,
      long_n = long_n,
      start_date = fetched$start_date,
      end_date = fetched$end_date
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
    payload <- market_payload()
    n_buy  <- sum(payload$df$Signal == "Buy", na.rm = TRUE)
    n_sell <- sum(payload$df$Signal == "Sell", na.rm = TRUE)
    wellPanel(
      strong(paste("Ticker:", payload$symbol)),
      paste0(" | Time Frame: ", payload$timeframe),
      paste0(" | Rows: ", nrow(payload$df)),
      paste0(" | Buy Crossovers: ", n_buy, " | Sell Crossovers: ", n_sell)
    )
  })

  output$price_chart <- renderPlot({
    payload <- market_payload()
    df <- payload$df

    p <- ggplot(df, aes(x = Date))

    if (identical(input$chart_type, "Line")) {
      p <- p + geom_line(aes(y = Close), color = "#1f4e78", linewidth = 0.9)
    } else if (identical(input$chart_type, "Area")) {
      p <- p +
        geom_area(aes(y = Close), fill = "#6baed6", alpha = 0.35) +
        geom_line(aes(y = Close), color = "#1f4e78", linewidth = 0.8)
    } else if (identical(input$chart_type, "Candlestick")) {
      p <- p +
        geom_segment(aes(x = Date, xend = Date, y = Low, yend = High), color = "#333333") +
        geom_rect(
          aes(
            xmin = Date - 0.35,
            xmax = Date + 0.35,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Direction
          ),
          color = "#333333",
          alpha = 0.85
        ) +
        scale_fill_manual(values = c("Up" = "#2ca02c", "Down" = "#d62728"))
    }

    if (isTRUE(input$show_ma)) {
      p <- p +
        geom_line(aes(y = SMA_Short, color = paste0("SMA ", payload$short_n)), linewidth = 0.8) +
        geom_line(aes(y = SMA_Long, color = paste0("SMA ", payload$long_n)), linewidth = 0.8, linetype = "dashed") +
        scale_color_manual(
          name = "Moving Averages",
          values = setNames(c("#ff7f0e", "#9467bd"),
                            c(paste0("SMA ", payload$short_n), paste0("SMA ", payload$long_n)))
        )
    }

    events <- df[df$Signal %in% c("Buy", "Sell"), , drop = FALSE]
    if (nrow(events) > 0) {
      p <- p +
        geom_point(
          data = events,
          aes(x = Date, y = Close, shape = Signal),
          size = 3.5,
          color = "#111111"
        ) +
        scale_shape_manual(values = c("Buy" = 24, "Sell" = 25)) +
        geom_text(
          data = events,
          aes(x = Date, y = Close, label = Signal),
          vjust = ifelse(events$Signal == "Buy", 1.8, -1.0),
          size = 3.2,
          fontface = "bold",
          color = "#111111"
        )
    }

    if (isTRUE(input$show_hold_labels)) {
      holds <- df[df$Signal == "Hold", , drop = FALSE]
      if (nrow(holds) > 0) {
        p <- p + geom_text(
          data = holds,
          aes(x = Date, y = Low, label = "H"),
          vjust = 1.2,
          size = 2.2,
          color = "#7f7f7f",
          check_overlap = TRUE
        )
      }
    }

    p +
      labs(
        title = paste0(payload$symbol, " - ", input$chart_type, " Chart (", payload$timeframe, ")"),
        x = "Date",
        y = "Price (USD)"
      ) +
      theme_minimal()
  })

  output$rsi_chart <- renderPlot({
    req(isTRUE(input$show_rsi))
    payload <- market_payload()
    df <- payload$df

    ggplot(df, aes(x = Date, y = RSI_14)) +
      geom_hline(yintercept = 70, linetype = "dashed", color = "#d62728") +
      geom_hline(yintercept = 30, linetype = "dashed", color = "#2ca02c") +
      geom_line(color = "#2b5c8f", linewidth = 0.8) +
      ylim(0, 100) +
      labs(title = "RSI (14)", x = "Date", y = "RSI") +
      theme_minimal()
  })

  output$macd_chart <- renderPlot({
    req(isTRUE(input$show_macd))
    payload <- market_payload()
    df <- payload$df

    ggplot(df, aes(x = Date)) +
      geom_col(aes(y = MACD_Hist), fill = "#b0bec5", alpha = 0.7) +
      geom_line(aes(y = MACD, color = "MACD"), linewidth = 0.8) +
      geom_line(aes(y = MACD_Signal, color = "Signal"), linewidth = 0.8, linetype = "dashed") +
      scale_color_manual(name = NULL, values = c("MACD" = "#1f77b4", "Signal" = "#ff7f0e")) +
      labs(title = "MACD (12, 26, 9)", x = "Date", y = "Value") +
      theme_minimal()
  })

  output$signals_table <- renderTable({
    payload <- market_payload()
    ev <- payload$df[payload$df$Signal %in% c("Buy", "Sell"), c("Date", "Signal", "Close", "SMA_Short", "SMA_Long")]
    if (nrow(ev) == 0) {
      return(data.frame(Message = "No Buy/Sell crossovers occurred in this date range."))
    }
    ev$Date <- as.character(ev$Date)
    ev
  })
}

shinyApp(ui = ui, server = server)
