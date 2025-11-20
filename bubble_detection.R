# ---- packages: install if needed, then load quietly -------------------------
pkgs <- c(
  "shiny", "quantmod", "dplyr", "lubridate",
  "xts", "zoo", "exuber", "ggplot2"
)
to_install <- pkgs[!(pkgs %in% rownames(installed.packages()))]
if (length(to_install) > 0) {
  install.packages(to_install, quiet = TRUE)
}
suppressPackageStartupMessages(
  invisible(lapply(pkgs, require, character.only = TRUE))
)

# ---- index choices (ETF + house price index) --------------------------------
index_choices <- c(
  "S&P 500 (SPY)"                     = "SPY",
  "Nasdaq 100 (QQQ)"                  = "QQQ",
  "US Technology (XLK)"               = "XLK",
  "US Financials (XLF)"               = "XLF",
  "US Energy (XLE)"                   = "XLE",
  "US House Price Index (CSUSHPINSA)" = "CSUSHPINSA"
)
symbols <- unname(index_choices)

# ---- helper: daily -> monthly last observation ------------------------------
daily_to_monthly_last <- function(x_xts) {
  idx <- xts::endpoints(x_xts, on = "months")
  x_xts[idx, ]
}

# ---- pre-download monthly series into a named list --------------------------
series_monthly <- lapply(symbols, function(sym) {
  if (sym == "CSUSHPINSA") {
    # Case–Shiller US national HPI from FRED (already monthly)
    hpi_xts <- tryCatch(
      suppressWarnings(
        quantmod::getSymbols(
          Symbols     = sym,
          src         = "FRED",
          from        = "1990-01-01",
          auto.assign = FALSE
        )
      ),
      error = function(e) NULL
    )
    if (is.null(hpi_xts) || nrow(hpi_xts) == 0) return(NULL)
    colnames(hpi_xts) <- "price"
    hpi_xts[is.finite(hpi_xts$price)]
  } else {
    # ETFs from Yahoo
    px_xts <- tryCatch(
      suppressWarnings(
        quantmod::getSymbols(
          Symbols     = sym,
          src         = "yahoo",
          from        = "1990-01-01",
          auto.assign = FALSE
        )
      ),
      error = function(e) NULL
    )
    if (is.null(px_xts) || nrow(px_xts) == 0) return(NULL)
    adj <- quantmod::Ad(px_xts)
    monthly_px <- daily_to_monthly_last(adj)
    colnames(monthly_px) <- "price"
    monthly_px[is.finite(monthly_px$price)]
  }
})
names(series_monthly) <- symbols
ok <- !vapply(series_monthly, is.null, logical(1))
series_monthly <- series_monthly[ok]
index_choices  <- index_choices[index_choices %in% names(series_monthly)]

# ========================= UI =================================================
ui <- fluidPage(
  titlePanel("Exuberance in Asset Prices (exuber bubble monitor)"),
  
  tags$head(
    tags$style(HTML("
      .value-box {
        padding: 10px 15px;
        border-radius: 6px;
        color: #fff;
        margin-bottom: 15px;
      }
      .value-box.positive { background-color: #d9534f; }
      .value-box.neutral  { background-color: #5bc0de; }
      .value-box.info     { background-color: #5cb85c; }
      .value-box h3 {
        margin-top: 0;
        margin-bottom: 5px;
        font-weight: 600;
      }
      .value-box p {
        margin-bottom: 0;
      }
    "))
  ),
  
  sidebarLayout(
    sidebarPanel(
      h4("1. Choose data"),
      radioButtons(
        "data_source",
        "Data source:",
        choices = c(
          "Preloaded indices (ETF + house)" = "preloaded",
          "Upload my own series"            = "upload"
        )
      ),
      
      conditionalPanel(
        "input.data_source == 'preloaded'",
        selectInput(
          "chosen_index",
          "Select index / sector / house price:",
          choices  = names(index_choices),
          selected = names(index_choices)[1]
        ),
        dateInput(
          "start_date",
          "Start sample at:",
          value = as.Date("1995-01-01"),
          min   = as.Date("1990-01-01")
        ),
        helpText(
          "Preloaded data are monthly prices (adjusted close for ETFs, ",
          "Case–Shiller index for house prices)."
        )
      ),
      
      conditionalPanel(
        "input.data_source == 'upload'",
        fileInput(
          "user_file",
          "Upload CSV with columns date, value",
          accept = c(".csv", "text/csv",
                     "text/comma-separated-values,text/plain")
        ),
        helpText(
          "Your series can be a price, P/D, P/E, etc. ",
          "The app logs the series and applies exuber to the log-level."
        )
      ),
      
      hr(),
      h4("2. Test settings"),
      numericInput(
        "min_duration",
        "Minimum bubble duration (in periods) to report:",
        value = 0,
        min   = 0,
        step  = 1
      ),
      helpText(
        "exuber::radf() on log-levels, default min window and lags, ",
        "Monte Carlo critical values."
      )
    ),
    
    mainPanel(
      fluidRow(
        column(width = 4, uiOutput("bubble_status_box")),
        column(width = 4, uiOutput("gsadf_box")),
        column(width = 4, uiOutput("crit95_box"))
      ),
      
      tabsetPanel(
        type = "tabs",
        tabPanel(
          "Price / series plot",
          br(),
          plotOutput("price_plot", height = "350px")
        ),
        tabPanel(
          "Bubble test plot",
          br(),
          plotOutput("exuber_plot", height = "350px")
        ),
        tabPanel(
          "Summary stats",
          br(),
          h4("ADF / SADF / GSADF vs Monte Carlo critical values"),
          tableOutput("stats_table"),
          br(),
          h4("Bubble episodes (date-stamped)"),
          tableOutput("ds_table")
        )
      )
    )
  )
)

# ========================= SERVER ============================================
server <- function(input, output, session) {
  
  # ---- 1. underlying monthly series (xts) -----------------------------------
  series_xts <- reactive({
    if (input$data_source == "preloaded") {
      sym <- index_choices[[input$chosen_index]]
      validate(need(!is.null(sym), "Please pick an index."))
      
      s_full <- series_monthly[[sym]]
      validate(
        need(!is.null(s_full),
             paste0("No stored data available for symbol ", sym, "."))
      )
      
      start_date <- as.Date(input$start_date)
      s <- s_full[index(s_full) >= start_date]
      
      n_ok <- NROW(s)
      validate(
        need(n_ok >= 30,
             paste0(
               "Only ", n_ok,
               " monthly observations after ",
               format(start_date, "%Y-%m-%d"),
               ". Try an earlier start date."
             ))
      )
      s
    } else {
      # upload branch: collapse to monthly last observation
      req(input$user_file)
      raw <- read.csv(input$user_file$datapath, stringsAsFactors = FALSE)
      names(raw) <- tolower(names(raw))
      
      date_col <- if ("date" %in% names(raw)) "date" else names(raw)[1]
      val_candidates <- setdiff(names(raw), date_col)
      validate(
        need(length(val_candidates) > 0,
             "CSV must have at least one non-date column for the series values.")
      )
      value_col <- if ("value" %in% val_candidates) "value" else val_candidates[1]
      
      df <- raw %>%
        dplyr::mutate(
          date  = lubridate::as_date(.data[[date_col]]),
          value = as.numeric(.data[[value_col]])
        ) %>%
        dplyr::filter(!is.na(date), is.finite(value)) %>%
        dplyr::arrange(date)
      
      validate(
        need(nrow(df) >= 50,
             "Need at least ~50 observations for a meaningful test.")
      )
      
      df_m <- df %>%
        dplyr::mutate(mon = zoo::as.yearmon(date)) %>%
        dplyr::group_by(mon) %>%
        dplyr::summarise(value = dplyr::last(value), .groups = "drop")
      
      xts::xts(df_m$value, order.by = as.Date(df_m$mon))
    }
  })
  
  # ---- 2. radf() on log-levels: ts + attach Date index ----------------------
  radf_est <- reactive({
    s <- series_xts()
    vals  <- as.numeric(s)
    dates <- as.Date(index(s))
    
    validate(
      need(length(vals) > 30, "Need at least ~30 usable observations."),
      need(all(is.finite(vals) & vals > 0),
           "Series must be strictly positive and finite to take logs.")
    )
    
    y_ts <- stats::ts(log(vals))        # class ts -> safe for your exuber version
    est  <- exuber::radf(y_ts)
    index(est) <- dates                 # attach Date index explicitly
    est
  })
  
  # ---- 3. summary table -----------------------------------------------------
  summary_tbl <- reactive({
    est    <- radf_est()
    s_list <- summary(est)              # uses radf_crit internally
    as.data.frame(s_list[[1]])          # single series
  })
  
  # ---- 4. bubble episodes: datestamp() + map to Dates -----------------------
  ds_full <- reactive({
    est <- radf_est()
    
    ds_list <- datestamp(
      est,
      min_duration = as.integer(input$min_duration),
      nonrejected  = TRUE
    )
    
    ds <- as.data.frame(ds_list[[1]])
    if (nrow(ds) == 0) return(ds)
    
    date_index <- index(est)            # now a Date vector
    
    ds$Start_Date <- as.Date(date_index[ds$Start])
    ds$End_Date   <- as.Date(date_index[ds$End])
    ds$Peak_Date  <- as.Date(date_index[ds$Peak])
    
    ds$Start_MMYY <- format(ds$Start_Date, "%m/%y")
    ds$Peak_MMYY  <- format(ds$Peak_Date,  "%m/%y")
    ds$End_MMYY   <- format(ds$End_Date,   "%m/%y")
    
    ds
  })
  
  # slimmed table for display
  output$ds_table <- renderTable({
    ds <- ds_full()
    if (is.null(ds) || nrow(ds) == 0) return(ds)
    ds[, c("Start_MMYY", "Peak_MMYY", "End_MMYY",
           "Duration", "Signal", "Ongoing")]
  }, digits = 0)
  
  # ---- 5. widget boxes ------------------------------------------------------
  output$bubble_status_box <- renderUI({
    ds <- ds_full()
    ongoing <- !is.null(ds) && nrow(ds) > 0 && any(ds$Ongoing)
    
    status_text <- if (is.null(ds) || nrow(ds) == 0) {
      "No exuberant episodes detected at 95%."
    } else if (ongoing) {
      "Bubble ON at last observation."
    } else {
      "Last identified bubble has ended."
    }
    
    div(
      class = paste("value-box", if (ongoing) "positive" else "neutral"),
      h3("Bubble status"),
      p(status_text)
    )
  })
  
  output$gsadf_box <- renderUI({
    s  <- summary_tbl()
    gs <- s[s$stat == "gsadf", , drop = FALSE]
    if (nrow(gs) == 0) return(NULL)
    div(
      class = "value-box info",
      h3("GSADF test"),
      p(sprintf("Statistic: %.3f", gs$tstat))
    )
  })
  
  output$crit95_box <- renderUI({
    s  <- summary_tbl()
    gs <- s[s$stat == "gsadf", , drop = FALSE]
    if (nrow(gs) == 0) return(NULL)
    div(
      class = "value-box info",
      h3("GSADF 95% CV"),
      p(sprintf("Critical value: %.3f", gs$`95`))
    )
  })
  
  # ---- 6. price plot with bubble shading ------------------------------------
  output$price_plot <- renderPlot({
    s <- series_xts()
    df_price <- data.frame(
      date  = as.Date(index(s)),
      value = as.numeric(s)
    )
    
    ds <- ds_full()
    shade_df <- NULL
    if (!is.null(ds) && nrow(ds) > 0) {
      shade_df <- ds %>%
        dplyr::select(Start_Date, End_Date) %>%
        dplyr::distinct() %>%
        dplyr::rename(xmin = Start_Date, xmax = End_Date)
    }
    
    p <- ggplot(df_price, aes(x = date, y = value))
    
    if (!is.null(shade_df) && nrow(shade_df) > 0) {
      p <- p +
        geom_rect(
          data        = shade_df,
          inherit.aes = FALSE,
          aes(
            xmin = xmin,
            xmax = xmax,
            ymin = -Inf,
            ymax = Inf
          ),
          fill  = "red",
          alpha = 0.12
        )
    }
    
    p +
      geom_line() +
      labs(
        x     = NULL,
        y     = "Series level",
        title = "Price / Series with Bubble Episodes Shaded"
      ) +
      theme_minimal()
  })
  
  # ---- 7. BSADF plot (exuber's own shading) ---------------------------------
  output$exuber_plot <- renderPlot({
    est <- radf_est()
    autoplot(
      est,
      min_duration = as.integer(input$min_duration),
      nonrejected  = TRUE
    ) +
      labs(
        x     = NULL,
        y     = NULL,
        title = "BSADF sequence and critical values"
      ) +
      scale_x_date(date_labels = "%m/%y") +
      theme_minimal()
  })
  
  # ---- 8. summary stats table -----------------------------------------------
  output$stats_table <- renderTable({
    summary_tbl()
  }, digits = 3)
}

shinyApp(ui, server)
