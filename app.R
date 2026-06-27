# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# v8.6 [MTF Overlay & Event Logic Fixed]

# 0. 環境競合の完全排除
options(shiny.autoload.r = FALSE)
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# ロジックの明示的読み込み
if (file.exists("R/load_data.R")) source("R/load_data.R")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #f8f9fa; font-family: 'Consolas', sans-serif; }
    .chart-box { border: 1px solid #dee2e6; background: white; border-radius: 8px; padding: 10px; }
  "))),
  
  titlePanel("ElliottWave Pro v8.6 [MTF Overlay Edition]"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("main_tf", "主軸ファイル (下位足)", choices = NULL),
      selectInput("sub_tf", "重畳ファイル (上位足)", choices = NULL),
      dateRangeInput("period_select", "解析期間", start = "2021-01-04", end = "2021-01-10"),
      hr(),
      sliderInput("y_zoom", "縦軸スケーリング", min = 0, max = 1000, value = 200),
      hr(),
      radioButtons("draw_mode", "描画機能",
                   choices = c("ズーム"="zoom", "ライン"="drawline", "文字"="text"),
                   selected = "zoom", inline = TRUE),
      textInput("text_input", "スタンプ文字", value = "1"),
      hr(),
      actionButton("run", "🚀 MTF解析実行", class = "btn-primary", width = "100%")
    ),
    
    mainPanel(
      width = 9,
      div(class = "chart-box", plotlyOutput("main_chart", height = "750px")),
      br(),
      verbatimTextOutput("debug_log")
    )
  )
)

server <- function(input, output, session) {
  
  # 内部変数
  user_shapes <- reactiveVal(list())
  user_texts <- reactiveVal(list())
  
  # 初期ファイルロード
  observe({
    files <- list.files(pattern = "\\.csv$", recursive = TRUE)
    updateSelectInput(session, "main_tf", choices = setNames(files, basename(files)))
    updateSelectInput(session, "sub_tf", choices = setNames(files, basename(files)))
  })
  
  # 解析エンジン（MTF統合）
  results <- eventReactive(input$run, {
    req(input$main_tf, input$sub_tf)
    
    # メイン足データ
    df_m <- load_data(input$main_tf)
    df_m_v <- df_m[as.Date(df_m$datetime_posix) >= input$period_select[1] & 
                     as.Date(df_m$datetime_posix) <= input$period_select[2], ]
    df_m_v$x_label <- format(df_m_v$datetime_posix, "%m/%d %H:%M")
    
    # 上位足データ（重畳用）
    df_s <- load_data(input$sub_tf)
    df_s_v <- df_s[as.Date(df_s$datetime_posix) >= input$period_select[1] & 
                     as.Date(df_s$datetime_posix) <= input$period_select[2], ]
    
    # 上位足のZigZagをメイン足の時間軸にマッピング
    zz_s <- TTR::ZigZag(df_s_v[, c("High", "Low")], change = 1, percent = TRUE)
    
    list(main = df_m_v, sub_zz = zz_s, sub_time = df_s_v$datetime_posix)
  })
  
  # チャートレンダリング（真のMTFオーバーレイ）
  output$main_chart <- renderPlotly({
    res <- results(); req(res$main)
    df_v <- res$main
    
    # スケーリング計算
    y_min <- min(df_v$Low); y_max <- max(df_v$High)
    pad <- (y_max - y_min) * (input$y_zoom / 1000)
    
    # IDからドットを除去（重要）
    SAFE_SOURCE <- "MTF_CHART_ROOT"
    
    p <- plot_ly(df_v, x = ~x_label, type = "candlestick", source = SAFE_SOURCE,
                 open = ~Open, high = ~High, low = ~Low, close = ~Close, name = "メイン足")
    
    # 上位足のZigZagをラインとして重ねる
    if(!is.null(res$sub_zz)) {
      # 上位足の日時をメイン足のx_label形式に変換して紐付け
      sub_x_labels <- format(res$sub_time, "%m/%d %H:%M")
      p <- p %>% add_lines(x = sub_x_labels, y = res$sub_zz, 
                           line = list(color = "rgba(255, 0, 255, 0.6)", width = 3),
                           name = "上位足ZigZag", inherit = FALSE)
    }
    
    p <- p %>% layout(
      yaxis = list(type = "log", range = log10(c(y_min - pad, y_max + pad))),
      xaxis = list(type = "category", rangeslider = list(visible = FALSE)),
      shapes = user_shapes(),
      annotations = user_texts(),
      dragmode = if(input$draw_mode == "text") "select" else input$draw_mode
    ) %>% config(modeBarButtonsToAdd = list("drawline", "drawrect", "eraseshape"), displaylogo = FALSE)
    
    # match.argエラーを回避する正しいイベント登録
    p <- event_register(p, "plotly_click")
    p <- event_register(p, "plotly_relayout")
    
    p
  })
  
  # 描画イベント同期
  observeEvent(event_data("plotly_relayout", source = "MTF_CHART_ROOT"), {
    ed <- event_data("plotly_relayout", source = "MTF_CHART_ROOT")
    if(!is.null(ed) && "shapes" %in% names(ed)) user_shapes(ed$shapes)
  })
  
  observeEvent(event_data("plotly_click", source = "MTF_CHART_ROOT"), {
    if(input$draw_mode == "text") {
      cl <- event_data("plotly_click", source = "MTF_CHART_ROOT")
      new_t <- list(x = cl$x, y = cl$y, text = input$text_input, showarrow=F, font=list(color="red", size=16))
      user_texts(c(user_texts(), list(new_text = new_t)))
    }
  })
  
  output$debug_log <- renderPrint({
    cat(">>> [Status] v8.6 統合MTFモード稼働中\n")
    if(input$run > 0) cat(">>> [Sync] メイン足:", nrow(results()$main), "行 / 上位足同期完了\n")
  })
}

shinyApp(ui, server)