library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

base_dir <- getwd()
source(file.path(base_dir, "R", "load_data.R"))
source(file.path(base_dir, "modules", "EW_Pro_DebugModule_v2.R"))

full_paths <- list.files(pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
if(length(full_paths) > 0) {
  short_names <- basename(full_paths)
  sort_idx <- order(as.numeric(gsub("[^0-9]", "", short_names)))
  file_choices <- setNames(gsub("\\\\", "/", full_paths[sort_idx]), short_names[sort_idx])
  choices_with_none <- c("なし" = "", file_choices)
} else { 
  file_choices <- c("なし" = "")
  choices_with_none <- c("なし" = "") 
}

ui <- fluidPage(
  titlePanel("ElliottWave Pro - Precision MTF Chart"),
  sidebarLayout(
    sidebarPanel(
      h4("🕯️ チャート表示設定"),
      selectInput("main_select", "表示用ローソク足", choices = file_choices),
      
      # 期間選定UI（サーバー側で動的に生成）
      uiOutput("period_ui"),
      
      hr(),
      h4("📈 重ね合わせ解析足 (MTF)"),
      selectInput("osc_1", "解析足 1 (主/マゼンタ)", choices = file_choices),
      selectInput("osc_2", "解析足 2 (従/シアン)", choices = choices_with_none, selected = ""),
      selectInput("osc_3", "解析足 3 (従/オレンジ)", choices = choices_with_none, selected = ""),
      hr(),
      checkboxGroupInput("tools", "分析ツール", choices=c("ZigZag", "Fibonacci"), selected="ZigZag"),
      actionButton("run", "🚀 解析実行", class = "btn-primary", style = "width: 100%;")
    ),
    mainPanel(
      plotlyOutput("mtf_plot", height = "800px"),
      hr(),
      EW_Pro_DebugUI("audit_log")
    )
  )
)

server <- function(input, output, session) {
  
  # データを一旦全て読み込む（期間選定UIのため）
  raw_data <- reactive({
    req(input$main_select)
    load_data(input$main_select)
  })
  
  # 読み込んだデータに基づき、期間選定ボックスを生成
  output$period_ui <- renderUI({
    df <- raw_data()
    req(df)
    n_rows <- nrow(df)
    tagList(
      h4("📅 表記期間選定"),
      sliderInput("range_idx", "表示範囲 (Index)", 
                  min = 1, max = n_rows, 
                  value = c(max(1, n_rows - 200), n_rows), # 初期値は最新200本
                  step = 1, width = "100%"),
      helpText(paste("全データ数:", n_rows, "件"))
    )
  })
  
  # 「解析実行」ボタンで解析対象データを確定
  loaded_data <- eventReactive(input$run, {
    req(input$main_select, input$range_idx)
    
    # 全データを取得し、選択された範囲でフィルタリング
    df_full <- raw_data()
    df_sub <- df_full[input$range_idx[1]:input$range_idx[2], ]
    
    list(main = df_sub,
         o1 = if(input$osc_1 != "") load_data(input$osc_1) else NULL,
         o2 = if(input$osc_2 != "") load_data(input$osc_2) else NULL,
         o3 = if(input$osc_3 != "") load_data(input$osc_3) else NULL)
  })
  
  output$mtf_plot <- renderPlotly({
    res <- loaded_data()
    req(res$main)
    
    df_v <- res$main
    start_dt <- min(df_v$datetime_posix)
    end_dt <- max(df_v$datetime_posix)
    
    # 縦軸の自動ズーム
    y_min <- min(df_v$Low, na.rm = TRUE)
    y_max <- max(df_v$High, na.rm = TRUE)
    y_pad <- (y_max - y_min) * 0.05
    
    # ローソク足: 常に黒枠のみ・中身透明・1px細線
    p <- plot_ly(df_v, x = ~datetime_posix, type="candlestick", 
                open=~Open, high=~High, low=~Low, close=~Close, name="Main Price",
                increasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)"),
                decreasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)")) %>% 
         layout(xaxis = list(rangeslider = list(visible = FALSE), range = c(start_dt, end_dt)),
                yaxis = list(range = c(y_min - y_pad, y_max + y_pad), fixedrange = FALSE),
                legend = list(orientation = "h", x = 0, y = 1.1))
    
    if("ZigZag" %in% input$tools) {
      add_mtf_zz <- function(plt, df, label, color) {
        if(is.null(df)) return(plt)
        zz <- TTR::ZigZag(df[,c("High","Low")], change=1, percent=T)
        # 解析足全体を計算してから、表示期間に重なる部分だけ描画
        plt %>% add_lines(data = df, x = ~datetime_posix, y = zz, 
                          name = paste(basename(label), "ZZ"), 
                          line = list(color = color, width = 1.5), inherit = FALSE)
      }
      p <- add_mtf_zz(p, res$o1, input$osc_1, "#ff00ff") # マゼンタ
      p <- add_mtf_zz(p, res$o2, input$osc_2, "#00ffff") # シアン
      p <- add_mtf_zz(p, res$o3, input$osc_3, "#ffa500") # オレンジ
    }
    p
  })
  
  observeEvent(input$run, {
    EW_Pro_DebugServer("audit_log", loaded_data()$main)
  })
}

shinyApp(ui, server)
