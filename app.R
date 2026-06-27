# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# v8.27 [Universal MTF Overlay & Robust Event Engine]

options(shiny.autoload.r = FALSE)
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# 資産保護: 高精度パースロジックを読み込み
if (file.exists("R/load_data.R")) source("R/load_data.R")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #f8f9fa; font-family: 'Consolas', monospace; }
    .sidebar-ui { background: white; border-radius: 4px; border: 1px solid #dee2e6; padding: 15px; }
  "))),
  titlePanel(tags$b("ElliottWave Pro v8.27 [MTF/Event Verified]")),
  
  sidebarLayout(
    sidebarPanel(width = 3,
                 div(class="sidebar-ui",
                     uiOutput("file_selector_main_ui"),
                     uiOutput("file_selector_sub_ui"),
                     dateRangeInput("period_select", "解析期間", start = "2021-01-04", end = "2021-01-10"),
                     hr(),
                     sliderInput("y_zoom", "垂直スケーリング (log調整)", min = 0, max = 500, value = 100),
                     radioButtons("draw_mode", "描画モード", 
                                  choices = c("ズーム"="zoom", "ライン"="drawline", "長方形"="drawrect", "文字"="text"), 
                                  selected = "zoom", inline = TRUE),
                     textInput("text_input", "スタンプ文字", value = "1"),
                     actionButton("run", "🚀 解析実行・環境同期", class = "btn-primary", width = "100%")
                 )
    ),
    mainPanel(width = 9,
              plotlyOutput("chart", height = "780px"),
              hr(),
              # 内部デバッグ用（イベントが本当に届いているか可視化）
              verbatimTextOutput("system_log")
    )
  )
)

server <- function(input, output, session) {
  
  # 以前から完成していた永続化資産（rds保存）を完全復旧
  user_shapes <- reactiveVal(if(file.exists("user_drawings.rds")) readRDS("user_drawings.rds") else list())
  user_texts <- reactiveVal(if(file.exists("user_texts.rds")) readRDS("user_texts.rds") else list())
  
  # UI生成
  output$file_selector_main_ui <- renderUI({
    files <- list.files(pattern = "\\.csv$", recursive = TRUE)
    selectInput("file_select", "メイン(下位足):", choices = setNames(files, basename(files)))
  })
  output$file_selector_sub_ui <- renderUI({
    files <- list.files(pattern = "\\.csv$", recursive = TRUE)
    selectInput("file_select_sub", "重畳(上位足):", choices = setNames(files, basename(files)))
  })
  
  # MTF統合解析エンジン (汎用マッピング)
  results <- eventReactive(input$run, {
    req(input$file_select, input$file_select_sub)
    
    # 1. メインデータ（下位足）の確定
    df_m <- load_data(input$file_select)
    df_v <- df_m[as.Date(df_m$datetime_posix) >= input$period_select[1] & 
                   as.Date(df_m$datetime_posix) <= input$period_select[2], ]
    df_v$x_label <- format(df_v$datetime_posix, "%m/%d %H:%M")
    
    # 2. 上位足データの読み込み
    df_s <- load_data(input$file_select_sub)
    # 上位足でZigZagを計算（change=1%は仮、後ほどUI連動も可能）
    zz_s <- TTR::ZigZag(df_s[, c("High", "Low")], change = 1, percent = TRUE)
    df_s$sub_zz <- zz_s
    
    # 3. 【核心】上位足をメイン足の軸にマッピング (Left Join)
    # これにより、上位足の余計な時刻データがメイン足の軸を壊すことを物理的に防止
    df_integrated <- df_v %>%
      left_join(df_s %>% select(datetime_posix, sub_zz), by = "datetime_posix")
    
    list(integrated = df_integrated)
  })
  
  output$chart <- renderPlotly({
    res <- results(); req(res$integrated)
    df_i <- res$integrated
    
    # 垂直スケーリング（対数軸上での正しい余白計算）
    y_min <- min(df_i$Low, na.rm=T); y_max <- max(df_i$High, na.rm=T)
    pad <- (y_max - y_min) * (input$y_zoom / 1000)
    
    # 通信エラーを根絶するためのクリーンな内部ID
    CORE_SOURCE <- "CORE_ENGINE_V827"
    
    p <- plot_ly(df_i, x = ~x_label, type = "candlestick", source = CORE_SOURCE,
                 open = ~Open, high = ~High, low = ~Low, close = ~Close,
                 increasing = list(line = list(color = "black", width = 1)),
                 decreasing = list(line = list(color = "black", width = 1), fillcolor = "red")) %>%
      layout(
        yaxis = list(type = "log", range = log10(c(y_min - pad, y_max + pad)), gridcolor = "#f0f0f0"),
        xaxis = list(type = "category", title = "", rangeslider = list(visible = FALSE)),
        shapes = user_shapes(),
        annotations = user_texts(),
        dragmode = if(input$draw_mode == "text") "select" else input$draw_mode,
        newshape = list(line = list(color = "orange", width = 2))
      )
    
    # 上位足ZigZagの重畳（同期済みデータを使用）
    # connectgaps = TRUE を指定し、上位足の点が飛んでいても線を繋げる
    if("sub_zz" %in% names(df_i)) {
      p <- p %>% add_lines(x = ~x_label, y = ~sub_zz, 
                           line = list(color = "magenta", width = 2), 
                           name = "上位足ZigZag", inherit = FALSE, connectgaps = TRUE)
    }
    
    # イベント登録をパイプラインで確実かつ個別に行う
    p <- event_register(p, "plotly_relayout")
    p <- event_register(p, "plotly_click")
    
    p %>% config(modeBarButtonsToAdd = list("drawline", "drawrect", "eraseshape"), displaylogo = FALSE)
  })
  
  # -------------------------------------------------------------------------
  # 同期イベント・永続化処理 (資産の完全保護)
  # -------------------------------------------------------------------------
  
  observeEvent(event_data("plotly_relayout", source = "CORE_ENGINE_V827"), {
    ed <- event_data("plotly_relayout", source = "CORE_ENGINE_V827")
    if (!is.null(ed) && "shapes" %in% names(ed)) {
      user_shapes(ed$shapes)
      saveRDS(ed$shapes, "user_drawings.rds")
    }
  })
  
  observeEvent(event_data("plotly_click", source = "CORE_ENGINE_V827"), {
    if(input$draw_mode == "text") {
      cl <- event_data("plotly_click", source = "CORE_ENGINE_V827")
      if(!is.null(cl)) {
        new_t <- list(x = cl$x, y = cl$y, text = input$text_input, showarrow = FALSE, 
                      font = list(color = "orange", size = 16))
        updated <- c(user_texts(), list(new_t))
        user_texts(updated); saveRDS(updated, "user_texts.rds")
      }
    }
  })
  
  output$system_log <- renderPrint({
    cat(">>> [System] v8.27 統合エンジンスキャニング...\n")
    if(input$run > 0) {
      cat(">>> [Data] メイン:", nrow(results()$integrated), "行同期完了\n")
      # イベントが正しくバインドされているか監視
      ev <- event_data("plotly_relayout", source = "CORE_ENGINE_V827")
      if(!is.null(ev)) cat(">>> [Event] 描画リレイアウト信号を確認: 正常\n")
    }
  })
}

shinyApp(ui, server)