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
