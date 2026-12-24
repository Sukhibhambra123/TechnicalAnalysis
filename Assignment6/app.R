# Sukhdeep Bhambra | BDA400 Assignment 6 | Visualization Phase
# AI assistance: ChatGPT drafted the Shiny layout and code. The student must
# run, inspect and verify the app and the historical examples before submission.
# Classroom-only historical visualization. No brokerage or order execution.

# 1. Data collection and setup ----------------------------------------------
library(shiny)
library(ggplot2)
library(quantmod)

# Use the Assignment 5 base-R indicators, kept in this single submission script.
# One arithmetic mean for each complete window.
sma <- function(data, period) {
  if (!is.numeric(data) || !is.numeric(period) || length(period) != 1L ||
      !is.finite(period) || period < 1 || period != floor(period))
    stop("data must be numeric and period must be a positive integer")
  if (length(data) < period)
    stop("Data length should be greater than or equal to the period")
  sma_values <- numeric(length(data) - period + 1L)
  for (i in seq_along(sma_values)) {
    window <- data[i:(i + period - 1L)]
    sma_values[i] <- sum(window) / period
  }
  return(sma_values)
}

ema <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0L ||
      !is.numeric(period) || length(period) != 1L ||
      !is.finite(period) || period < 1 || period != floor(period))
    stop("Enter numeric data and a positive integer period")
  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))
  ema_values[1L] <- data[1L]
  if (length(data) > 1L) {
    for (i in 2:length(data)) {
      ema_values[i] <- ema_values[i - 1L] +
        multiplier * (data[i] - ema_values[i - 1L])
    }
  }
  return(ema_values)
}

# Requires ema.R to be sourced first.
macd <- function(data, short_period, long_period, signal_period) {
  short_ema <- ema(data, short_period)
  long_ema <- ema(data, long_period)
  macd_line <- short_ema - long_ema
  signal_line <- ema(macd_line, signal_period)
  histogram <- macd_line - signal_line
  result <- list(macd_line = macd_line, signal_line = signal_line,
                 histogram = histogram)
  return(result)
}

# Wilder smoothing: initialize from the first period changes once.
rsi <- function(data, period) {
  if (!is.numeric(data) || length(data) == 0L ||
      !is.numeric(period) || length(period) != 1L ||
      !is.finite(period) || period < 1 || period != floor(period))
    stop("Enter numeric data and a positive integer period")
  n <- length(data)
  rsi_values <- rep(NA_real_, n)
  if (n <= period) return(rsi_values)
  diff_values <- diff(data)
  gains <- pmax(diff_values, 0)
  losses <- pmax(-diff_values, 0)
  avg_gain <- sum(gains[seq_len(period)]) / period
  avg_loss <- sum(losses[seq_len(period)]) / period
  value <- function(gain, loss) {
    if (is.na(gain) || is.na(loss)) return(NA_real_)
    if (loss == 0) return(if (gain == 0) 50 else 100)
    100 - 100 / (1 + gain / loss)
  }
  rsi_values[period + 1L] <- value(avg_gain, avg_loss)
  if (n > period + 1L) {
    for (i in (period + 2L):n) {
      avg_gain <- (avg_gain * (period - 1L) + gains[i - 1L]) / period
      avg_loss <- (avg_loss * (period - 1L) + losses[i - 1L]) / period
      rsi_values[i] <- value(avg_gain, avg_loss)
    }
  }
  return(rsi_values)
}

# Historical course portfolio from the earlier TechnicalAnalysis project.
symbols <- c("AAPL", "MSFT", "AMZN", "TSLA", "NVDA")

# Fixed historical observation window. Additional earlier observations allow
# long moving averages to warm up, including when monthly aggregation is used.
load_history <- function(symbol) {
  x <- getSymbols(symbol, src = "yahoo", from = "2018-01-01",
                  to = "2024-01-01", auto.assign = FALSE)
  d <- data.frame(Date = as.Date(zoo::index(x)), Open = as.numeric(Op(x)),
                  High = as.numeric(Hi(x)), Low = as.numeric(Lo(x)),
                  Close = as.numeric(Cl(x)), Volume = as.numeric(Vo(x)))
  d <- d[complete.cases(d), , drop = FALSE]
  d[order(d$Date), , drop = FALSE]
}

aggregate_history <- function(d, frame) {
  if (frame == "Daily" || nrow(d) == 0L) return(d)
  group <- if (frame == "Weekly") {
    format(d$Date - (as.integer(format(d$Date, "%u")) - 1L), "%Y-%m-%d")
  } else format(d$Date, "%Y-%m")
  z <- lapply(split(d, group), function(g) {
    data.frame(Date = tail(g$Date, 1), Open = g$Open[1],
               High = max(g$High), Low = min(g$Low),
               Close = tail(g$Close, 1), Volume = sum(g$Volume))
  })
  result <- do.call(rbind, z)
  rownames(result) <- NULL
  result[order(result$Date), , drop = FALSE]
}

# 2. Shiny interactive interface -------------------------------------------
ui <- fluidPage(
  tags$head(tags$style(HTML("
    body {background:#f5f7fa;color:#172538;font-family:Arial,sans-serif}
    .container-fluid {max-width:1440px;padding:24px}
    .well {background:#ffffff;border:1px solid #dce3eb;border-radius:12px;
           box-shadow:none;padding:20px}
    .panel-main {background:white;border:1px solid #dce3eb;border-radius:12px;
                 padding:18px;margin-bottom:16px}
    h2 {font-size:28px;font-weight:700;margin-bottom:5px}
    h3 {font-size:18px;font-weight:700;margin-top:0}
    .muted-note {color:#526275;font-size:13px;line-height:1.5}
    .form-control {border-radius:6px}
  "))),
  titlePanel("Historical Portfolio Dashboard"),
  p(class = "muted-note", "BDA400 Assignment 6 | Sukhdeep Bhambra | Historical classroom analysis, not a current trading recommendation."),
  sidebarLayout(
    sidebarPanel(width = 3,
      h3("Data and chart"),
      selectInput("symbol", "Stock symbol", choices = symbols),
      dateRangeInput("dates", "Historical date range", start = "2023-01-01",
                     end = "2023-07-01", min = "2023-01-01", max = "2023-12-31"),
      selectInput("frame", "Time frame", c("Daily", "Weekly", "Monthly")),
      selectInput("chart", "Chart type", c("Line", "Candlestick", "Area")),
      hr(),
      h3("Indicator layers"),
      checkboxGroupInput("indicators", NULL,
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = c("Moving Averages", "RSI", "MACD")),
      checkboxInput("annotations", "Show historical crossover labels", TRUE),
      checkboxInput("holds", "Include Hold labels", FALSE),
      p(class = "muted-note", "20- and 50-period averages. Buy/Sell labels identify historical classroom crossover events; Hold means no crossing. No orders are placed."),
      actionButton("refresh", "Reload historical data")
    ),
    mainPanel(width = 9,
      div(class = "panel-main",
          h3(textOutput("series_title")),
          textOutput("status"),
          plotOutput("stock_chart", height = "690px")),
      div(class = "panel-main",
          h3("Recent historical observations"),
          tableOutput("data_table"))
    )
  )
)

# 3. Reactive data and indicator layers --------------------------------------
server <- function(input, output, session) {
  cache <- reactiveVal(list())
  fetched <- reactive({
    input$refresh
    sym <- input$symbol
    current <- isolate(cache())
    # Reload when button is pressed; otherwise reuse a cached symbol.
    key <- paste(sym, input$refresh, sep = ":")
    if (!is.null(current[[key]])) return(current[[key]])
    result <- tryCatch(load_history(sym), error = function(e) e)
    if (!inherits(result, "error")) {
      current[[key]] <- result
      cache(current)
    }
    result
  })

  whole <- reactive({
    result <- fetched()
    validate(need(!inherits(result, "error"),
                  if (inherits(result, "error")) paste("Historical data unavailable:", conditionMessage(result)) else ""))
    validate(need(nrow(result) > 0L, "No data returned from Yahoo Finance."))
    d <- aggregate_history(result, input$frame)
    n <- nrow(d)
    align_sma <- function(period) {
      if (n < period) return(rep(NA_real_, n))
      c(rep(NA_real_, period - 1L), sma(d$Close, period))
    }
    d$SMA20 <- align_sma(20)
    d$SMA50 <- align_sma(50)
    d$RSI <- rsi(d$Close, 14)
    m <- macd(d$Close, 12, 26, 9)
    d$MACD <- m$macd_line
    d$MACDSignal <- m$signal_line
    d$Histogram <- m$histogram

    # 4. Historical classroom crossover rule and annotations ----------------
    # Compare consecutive observations. "Hold" is no change of relation,
    # not advice about holding a position.
    d$Signal <- rep("Unavailable", n)
    if (n >= 2L) {
      for (i in 2:n) {
        values <- c(d$SMA20[i], d$SMA50[i], d$SMA20[i-1L], d$SMA50[i-1L])
        if (anyNA(values)) next
        d$Signal[i] <- if (d$SMA20[i] > d$SMA50[i] &&
                             d$SMA20[i-1L] <= d$SMA50[i-1L]) {
          "Buy"
        } else if (d$SMA20[i] < d$SMA50[i] &&
                   d$SMA20[i-1L] >= d$SMA50[i-1L]) {
          "Sell"
        } else "Hold"
      }
    }
    d
  })

  visible <- reactive({
    req(input$dates, input$frame)
    d <- whole()
    d <- d[d$Date >= input$dates[1] & d$Date <= input$dates[2], , drop = FALSE]
    validate(need(nrow(d) > 0L, "No observations in this date range. Expand the range."))
    d
  })

  output$series_title <- renderText(paste(input$symbol, "-", input$frame, input$chart))
  output$status <- renderText({
    d <- visible()
    paste(nrow(d), "historical observations | Yahoo Finance |",
          format(min(d$Date)), "to", format(max(d$Date)))
  })

  output$stock_chart <- renderPlot({
    d <- visible()
    panel_names <- c("Price (USD)", if ("RSI" %in% input$indicators) "RSI (0-100)",
                     if ("MACD" %in% input$indicators) "MACD")
    # Shared date axis with distinct y scales. Moving averages overlay price;
    # RSI and MACD are faceted to avoid mixing incomparable units.
    price <- d
    price$Panel <- factor("Price (USD)", levels = panel_names)
    price$Direction <- ifelse(price$Close >= price$Open, "Up", "Down")
    step <- if (nrow(price) > 1L) median(as.numeric(diff(price$Date))) else 1
    width <- max(0.6, step * 0.62)
    p <- ggplot() +
      theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_blank(),
            strip.text = element_text(face = "bold", hjust = 0),
            legend.position = "bottom",
            plot.margin = margin(12, 15, 12, 12)) +
      labs(x = "Historical date", y = NULL, colour = NULL, fill = NULL)
    if (input$chart == "Line") {
      p <- p + geom_line(data = price, aes(Date, Close), color = "#245b94", linewidth = 0.8)
    } else if (input$chart == "Area") {
      p <- p + geom_area(data = price, aes(Date, Close), fill = "#a4c8e8", alpha = 0.75) +
        geom_line(data = price, aes(Date, Close), color = "#245b94", linewidth = 0.7)
    } else {
      p <- p + geom_segment(data = price, aes(x = Date, xend = Date, y = Low,
                  yend = High, color = Direction), linewidth = 0.65) +
        geom_rect(data = price, aes(xmin = Date - width/2, xmax = Date + width/2,
                   ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                   fill = Direction), color = NA)
    }
    if ("Moving Averages" %in% input$indicators) {
      p <- p + geom_line(data = price, aes(Date, SMA20, color = "SMA20"), linewidth = 0.8, na.rm = TRUE) +
        geom_line(data = price, aes(Date, SMA50, color = "SMA50"), linewidth = 0.8, na.rm = TRUE)
    }
    if (isTRUE(input$annotations)) {
      signals <- price[price$Signal %in% c("Buy", "Sell",
                           if (isTRUE(input$holds)) "Hold"), , drop = FALSE]
      if (nrow(signals) > 0L) {
        p <- p + geom_point(data = signals, aes(Date, Close, color = Signal), size = 2.1) +
          geom_text(data = signals, aes(Date, Close, label = Signal, color = Signal),
                    vjust = -0.8, size = 3, check_overlap = TRUE, show.legend = FALSE)
      }
    }
    if ("RSI" %in% input$indicators) {
      rs <- d; rs$Panel <- factor("RSI (0-100)", levels = panel_names)
      p <- p + geom_line(data = rs, aes(Date, RSI, color = "RSI"), linewidth = 0.75, na.rm = TRUE) +
        geom_hline(data = data.frame(Panel = factor("RSI (0-100)", levels = panel_names),
                                    level = c(30,70)), aes(yintercept = level), linetype = "dashed", color = "#acb8c4")
    }
    if ("MACD" %in% input$indicators) {
      mc <- d; mc$Panel <- factor("MACD", levels = panel_names)
      p <- p + geom_col(data = mc, aes(Date, Histogram), width = width,
                        fill = "#9bb7c6", alpha = 0.7) +
        geom_line(data = mc, aes(Date, MACD, color = "MACD"), linewidth = 0.75) +
        geom_line(data = mc, aes(Date, MACDSignal, color = "Signal line"), linewidth = 0.75)
    }
    p <- p + facet_grid(Panel ~ ., scales = "free_y", drop = TRUE) +
      scale_color_manual(values = c("Up"="#21816b", "Down"="#b94645",
        "SMA20"="#d68b26", "SMA50"="#7048a1", "Buy"="#21816b",
        "Sell"="#b94645", "Hold"="#6b7280", "RSI"="#21816b",
        "MACD"="#245b94", "Signal line"="#d68b26")) +
      scale_fill_manual(values = c("Up"="#21816b", "Down"="#b94645")) +
      scale_x_date(date_labels = "%b %Y") +
      scale_y_continuous(expand = expansion(mult = c(0.05, 0.12)))
    print(p)
  }, res = 96)
  output$data_table <- renderTable({
    d <- visible()
    result <- tail(d[, c("Date", "Open", "High", "Low", "Close", "Signal")], 8)
    result$Date <- format(result$Date)
    result
  }, digits = 2, striped = TRUE, bordered = FALSE)
}

shinyApp(ui, server)
