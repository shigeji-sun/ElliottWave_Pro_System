
#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/inst/shiny/server.R
library(shiny)
library(plotly)
library(DT)
library(TTR)

server <- function(input, output, session) {
  
  cache_dir <- "data_cache"
  
  ensure_cache_dir <- function() {
    if (!dir.exists(cache_dir)) {
      dir.create(cache_dir, recursive = TRUE)
    }
  }
  
  loaded_data <- reactive({
    req(input$file_csv)
    
    df <- load_data(input$file_csv$datapath)
    df <- preprocess_data(df)
    df
  })
  
  filtered_data <- reactive({
    df <- loaded_data()
    
    if (!"DateTime" %in% names(df)) {
      return(df)
    }
    
    start_date <- as.POSIXct(input$date_range[1], tz = "Asia/Tokyo")
    end_date <- as.POSIXct(input$date_range[2], tz = "Asia/Tokyo") + 24 * 60 * 60 - 1
    
    df[df$DateTime >= start_date & df$DateTime <= end_date, ]
  })
  
  output$dataTable <- DT::renderDT({
    filtered_data()
  })
  
  output$candlePlot <- plotly::renderPlotly({
    df <- filtered_data()
    req(df)
    
    p <- plot_candlestick(
      df,
      color_incr = input$color_incr,
      color_decr = input$color_decr
    )
    
    if ("RSI" %in% input$indicators) {
      rsi <- TTR::RSI(df$終値, n = 14)
      p <- plotly::add_lines(
        p,
        x = df$DateTime,
        y = rsi,
        yaxis = "y2",
        name = "RSI",
        line = list(color = "blue")
      )
    }
    
    if ("SMA" %in% input$indicators) {
      sma <- TTR::SMA(df$終値, n = 20)
      p <- plotly::add_lines(
        p,
        x = df$DateTime,
        y = sma,
        name = "SMA",
        line = list(color = "orange")
      )
    }
    
    if ("MACD" %in% input$indicators) {
      macd_vals <- TTR::MACD(df$終値)
      p <- plotly::add_lines(
        p,
        x = df$DateTime,
        y = macd_vals$macd,
        name = "MACD",
        line = list(color = "green")
      )
    }
    
    plotly::layout(
      p,
      yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE)
    )
  })
  
  observeEvent(input$save_cache, {
    req(input$file_csv)
    ensure_cache_dir()
    
    df <- loaded_data()
    cache_path <- file.path(
      cache_dir,
      paste0(tools::file_path_sans_ext(input$file_csv$name), ".rds")
    )
    
    saveRDS(df, cache_path)
  })
  
  observeEvent(input$clear_cache, {
    if (dir.exists(cache_dir)) {
      files <- list.files(cache_dir, full.names = TRUE)
      if (length(files) > 0) {
        file.remove(files)
      }
    }
  })
  
  output$cacheTable <- DT::renderDT({
    if (!dir.exists(cache_dir)) {
      return(data.frame(File = character(0)))
    }
    
    files <- list.files(cache_dir, full.names = TRUE)
    data.frame(File = basename(files), stringsAsFactors = FALSE)
  })
  
  output$debugInfo <- renderPrint({
    cache_files <- if (dir.exists(cache_dir)) list.files(cache_dir) else character(0)
    
    list(
      LoadedRows = if (exists("loaded_data")) nrow(loaded_data()) else NA_integer_,
      FilteredRows = if (exists("filtered_data")) nrow(filtered_data()) else NA_integer_,
      SelectedIndicators = input$indicators,
      CacheFiles = cache_files
    )
  })
}
