# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# v8.72 [Full Drawing Tools: Vertical, Arrow, Text-Attr, Zoom & Home]

options(shiny.autoload.r = FALSE, warn = -1)
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

if (file.exists("R/load_data.R")) source("R/load_data.R")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #f8f9fa; font-family: 'Consolas', 'MS Gothic', monospace; }
    .well { background-color: #ffffff; padding: 10px; border: 1px solid #dee2e6; }
    .chart-wrapper { overflow-x: auto; width: 100%; border: 1px solid #dee2e6; background: white; }
    .btn-nav { margin: 2px; padding: 5px 10px; font-weight: bold; }
  "))),
  
  titlePanel(tags$div(tags$b("ElliottWave Pro System"), tags$small("v8.72 [Professional Toolset]"))),
  
  sidebarLayout(
    sidebarPanel(width = 3,
                 wellPanel(
                   div(style="font-weight:bold; margin-bottom:5px;", "📊 ナビゲーション"),
                   fluidRow(
                     column(4, actionButton("home", "🏠 Home", class="btn-nav", width="100%")),
                     column(4, actionButton("zoom_in", "➕ 拡大", class="btn-nav", width="100%")),
                     column(4, actionButton("zoom_out", "➖ 縮小", class="btn-nav", width="100%"))
                   ),
                   hr(),
                   div(style="font-weight:bold; margin-bottom:5px;", "🎨 作図ツールモード"),
                   radioButtons("draw_mode", NULL, 
                                choices = c("移動"="zoom", "トレンド"="drawline", "平行線"="drawparallel", 
                                            "水平線"="drawhline", "鉛直線"="drawvline", "矢印"="drawarrow", 
                                            "長方形"="drawrect", "文字"="text"), 
                                selected = "zoom", inline = TRUE),
                   hr(),
                   div(style="font-weight:bold; margin-bottom:5px;", "🖋️ 共通属性 (線・文字)"),
                   fluidRow(
                     column(4, selectInput("line_color", "色", choices = c("橙"="#FFA500", "赤"="#FF0000", "黒"="#000000", "青"="#0000FF"), selected = "#FFA500")),
                     column(4, selectInput("line_width", "太さ", choices = c("1"=1, "2"=2, "3"=3, "5"=5), selected = 1)),
                     column(4, selectInput("font_type", "字体", choices = c("標準"="Arial", "明朝"="serif", "等幅"="monospace"), selected = "Arial"))
                   ),
                   hr(),
                   div(style="font-weight:bold; margin-bottom:5px;", "🔤 文字入力設定"),
                   textInput("text_input", "表示テキスト", value = "1"),
                   checkboxInput("text_bold", "太字(B)", value = FALSE),
                   hr(),
                   div(style="font-weight:bold; margin-bottom:5px;", "📐 解析 / フィボナッチ"),
                   uiOutput("fibo_ui"),
                   checkboxInput("show_rsi", "RSI表示", value = TRUE),
                   actionButton("run", "🚀 解析実行・環境同期", class = "btn-primary", width = "100%"),
                   br(), br(),
                   actionButton("undo", "↩️ 元に戻す", class="btn-warning btn-sm", width="48%"),
                   actionButton("clear_all", "🗑️ 全削除", class = "btn-danger btn-sm", width="48%")
                 )
    ),
    
    mainPanel(width = 9,
              tabsetPanel(
                tabPanel("📈 チャート", div(class = "chart-wrapper", uiOutput("dynamic_plot_ui"))),
                tabPanel("🛡️ 監査ボード", uiOutput("audit_ui"))
              )
    )
  )
)

server <- function(input, output, session) {
  
  # 状態管理
  user_shapes <- reactiveVal(if(file.exists("user_drawings.rds")) readRDS("user_drawings.rds") else list())
  user_texts <- reactiveVal(if(file.exists("user_texts.rds")) readRDS("user_texts.rds") else list())
  view_range <- reactiveValues(x = NULL, y = NULL)
  
  # --- [Home / Zoom 処理] ---
  observeEvent(input$home, { session$reload() })
  observeEvent(input$zoom_in, { # 中心に向かって30%縮小（拡大表示）
    req(view_range$x); dx <- diff(view_range$x) * 0.15; dy <- diff(view_range$y) * 0.15
    view_range$x <- c(view_range$x[1] + dx, view_range$x[2] - dx)
    view_range$y <- c(view_range$y[1] + dy, view_range$y[2] - dy)
  })
  
  # --- [解析ロジック] ---
  results <- eventReactive(input$run, {
    req(input$file_select)
    df <- load_data(input$file_select)
    df$rsi <- TTR::RSI(df$Close, n = 14)
    list(main = df)
  })
  
  # --- [Plotly 描画: 鉛直線・矢印・文字属性対応] ---
  output$dynamic_plot_ui <- renderUI({
    res <- results(); req(res$main)
    plotlyOutput("chart", height = "800px")
  })
  
  output$chart <- renderPlotly({
    res <- results(); req(res$main); df_i <- res$main
    
    p <- plot_ly(df_i, x = ~datetime_posix, type = "candlestick",
                 open = ~Open, high = ~High, low = ~Low, close = ~Close,
                 increasing = list(line = list(color = "#000000", width = 1), fillcolor = "rgba(0,0,0,0)"),
                 decreasing = list(line = list(color = "#000000", width = 1), fillcolor = "rgba(0,0,0,0)")) %>%
      layout(yaxis = list(type = "log", title = "Price (Log)"), 
             xaxis = list(title = "Time", rangeslider = list(visible = F)))
    
    # 既存の注釈(文字スタンプ)を追加
    if(length(user_texts()) > 0) {
      for(txt in user_texts()) {
        p <- p %>% add_annotations(x = txt$x, y = txt$y, text = txt$text, showarrow = F,
                                   font = list(color = txt$color, size = txt$size, family = txt$family))
      }
    }
    
    p %>% layout(source = "EW_CORE", shapes = user_shapes(), dragmode = input$draw_mode,
                 newshape = list(line = list(color = input$line_color, width = as.numeric(input$line_width))))
  })
  
  # --- [作図イベント同期] ---
  observe({
    ed <- event_data("plotly_relayout", source = "EW_CORE")
    if(!is.null(ed) && "shapes" %in% names(ed)) {
      new_sh <- ed$shapes; last_s <- new_sh[[length(new_sh)]]
      
      # 鉛直線(drawvline)の論理化
      if(input$draw_mode == "drawvline" && !is.null(last_s$x0)) {
        last_s$y0 <- 0; last_s$y1 <- 1; last_s$yref <- "paper" # 上下端まで
        new_sh[[length(new_sh)]] <- last_s
      }
      # 矢印(drawarrow)の論理化
      if(input$draw_mode == "drawarrow") {
        # Plotlyのshapeにarrowheadを追加
        last_s$line$arrowhead <- 2; new_sh[[length(new_sh)]] <- last_s
      }
      
      user_shapes(new_sh); saveRDS(new_sh, "user_drawings.rds")
    }
  })
  
  # 文字入力のクリック同期
  observe({
    clk <- event_data("plotly_click", source = "EW_CORE")
    if(!is.null(clk) && input$draw_mode == "text") {
      new_txt <- list(x = clk$x, y = clk$y, text = input$text_input,
                      color = input$line_color, family = input$font_type,
                      size = as.numeric(input$line_width) * 10)
      curr <- user_texts(); curr[[length(curr)+1]] <- new_txt
      user_texts(curr); saveRDS(curr, "user_texts.rds")
    }
  })
  
  observeEvent(input$undo, { # Undo
    sh <- user_shapes(); if(length(sh) > 0) user_shapes(sh[-length(sh)])
    tx <- user_texts(); if(length(tx) > 0) user_texts(tx[-length(tx)])
  })
}

shinyApp(ui, server)