# app.R (最終安定版：デバッグ完全稼働・全期間アクセス・精密描画)
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# --- 内部モジュール定義 (Sourcingエラーを回避するため直接記載) ---
`%||%` <- function(a, b) if (!is.null(a)) a else b

EW_Pro_DebugUI <- function(id) {
  ns <- NS(id)
  tagList(
    hr(),
    h4("🛠️ システム稼働・最適化監査レポート"),
    div(style = "background-color: #f8f9fa; padding: 15px; border-radius: 5px; border: 1px solid #ddd;",
        verbatimTextOutput(ns("system_stats")),
        h5("📊 表示データプレビュー (先頭5行)"),
        tableOutput(ns("data_snapshot"))
    )
  )
}

EW_Pro_DebugServer <- function(id, df_reactive) {
  moduleServer(id, function(input, output, session) {
    get_df <- reactive({
      tryCatch({ df_reactive() }, error = function(e) { NULL })
    })
    output$system_stats <- renderText({
      df <- get_df()
      if (is.null(df) || nrow(df) == 0) return("⌛ 解析実行待ち... (解析ボタンを押してください)")
      cache_hit <- attr(df, "cache_hit") %||% FALSE
      proc_time <- attr(df, "proc_time") %||% "N/A"
      paste0(
        "##################################################\n",
        "🚀 最適化ステータス: ", ifelse(cache_hit == TRUE, "✅ [CACHE HIT] 高速ロード完了", "⚠️ [CALCULATED] 新規計算実行"), "\n",
        "⏱️ 処理時間        : ", proc_time, " sec\n",
        "📈 表示本数        : ", nrow(df), " bars\n",
        "📅 表示範囲        : ", min(df$datetime), " ～ ", max(df$datetime), "\n",
        "##################################################"
      )
    })
    output$data_snapshot <- renderTable({
      df <- get_df(); req(df); head(df %>% select(datetime, Open, High, Low, Close), 5)
    })
  })
}
# --- モジュール定義終了 ---

base_dir <- gsub("\\\\", "/", getwd())
source(file.path(base_dir, "R", "load_data.R"))
source(file.path(base_dir, "R", "wave_logic.R"))

# CSVファイル一覧の構築
full_paths <- list.files(pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
if(length(full_paths) > 0) {
  short_names <- basename(full_paths)
  sort_idx <- order(as.numeric(gsub("[^0-9]", "", short_names)))
  file_choices <- setNames(gsub("\\\\", "/", full_paths[sort_idx]), short_names[sort_idx])
  choices_with_none <- c("なし" = "", file_choices)
} else { 
  file_choices <- c("なし" = ""); choices_with_none <- c("なし" = "") 
}

ui <- fluidPage(
  titlePanel("ElliottWave Pro - Precision MTF Chart"),
  sidebarLayout(
    sidebarPanel(
      h4("🕯️ チャート表示設定"),
      selectInput("main_select", "表示用ローソク足", choices = file_choices),
      hr(),
      h4("📅 精密期間選定"),
      helpText("CSV全体の期間内から自由な位置を選択できます。"),
      verbatimTextOutput("data_range_info"),
      uiOutput("date_picker_ui"),
      numericInput("num_bars", "表示本数", value = 200, min = 10, max = 5000),
      fluidRow(
        column(6, actionButton("prev_btn", "◀ 1本戻る", style="width:100%")),
        column(6, actionButton("next_btn", "1本進む ▶", style="width:100%"))
      ),
      hr(),
      h4("📈 重ね合わせ解析足 (MTF)"),
      sliderInput("zz_pct", "ZigZag 変化率 (%)", min = 0.1, max = 5.0, value = 1.0, step = 0.1),
      selectInput("osc_1", "解析足 1 (主/マゼンタ)", choices = file_choices),
      selectInput("osc_2", "解析足 2 (従/シアン)", choices = file_choices, selected = ""),
      selectInput("osc_3", "解析足 3 (従/オレンジ)", choices = choices_with_none, selected = ""),
      hr(),
      checkboxGroupInput("tools", "分析ツール", choices=c("ZigZag", "Fibonacci"), selected="ZigZag"),
      actionButton("run", "🚀 解析実行", class = "btn-primary", style = "width: 100%; font-size: 1.2em; font-weight: bold;")
    ),
    mainPanel(
      plotlyOutput("mtf_plot", height = "800px"),
      EW_Pro_DebugUI("audit_log")
    )
  )
)

server <- function(input, output, session) {
  # 表示位置(Index)を保持するリアクティブ値
  current_idx <- reactiveVal(1)
  
  # 全データを読み込む (ファイル変更時のみ実行)
  raw_data <- reactive({
    req(input$main_select)
    load_data(input$main_select)
  })
  
  # ファイル変更時に初期位置を末尾にセット
  observeEvent(input$main_select, {
    df <- raw_data()
    current_idx(max(1, nrow(df) - input$num_bars))
  })
  
  # データ範囲の表示
  output$data_range_info <- renderText({
    df <- raw_data(); req(df)
    paste0("全体期間: ", min(df$datetime), "\n          〜 ", max(df$datetime))
  })
  
  # ダイナミックな期間選定UI (カレンダー範囲をCSVに合わせる)
  output$date_picker_ui <- renderUI({
    df <- raw_data(); req(df)
    current_dt <- df$datetime_posix[current_idx()]
    tagList(
      dateInput("start_date", "開始日", value = as.Date(current_dt), 
                min = as.Date(min(df$datetime_posix)), max = as.Date(max(df$datetime_posix))),
      fluidRow(
        column(6, selectInput("start_hour", "時", choices = sprintf("%02d", 0:23), selected = format(current_dt, "%H"))),
        column(6, selectInput("start_min", "分", choices = sprintf("%02d", 0:59), selected = format(current_dt, "%M")))
      )
    )
  })
  
  # UIの時刻変更に同期 (解析実行を待たずに位置を更新)
  observeEvent(list(input$start_date, input$start_hour, input$start_min), {
    df <- raw_data(); req(df, input$start_date)
    target_dt <- as.POSIXct(paste(input$start_date, paste0(input$start_hour, ":", input$start_min, ":00")), tz = "UTC")
    current_idx(which.min(abs(as.numeric(df$datetime_posix - target_dt))))
  })
  
  observeEvent(input$prev_btn, { current_idx(max(1, current_idx() - 1)) })
  observeEvent(input$next_btn, { current_idx(min(nrow(raw_data()), current_idx() + 1)) })
  
  # 【解析実行】でデータを確定
  loaded_data <- eventReactive(input$run, {
    df_full <- raw_data(); req(df_full)
    start <- current_idx()
    end <- min(nrow(df_full), start + input$num_bars - 1)
    df_sub <- df_full[start:end, ]
    df_sub$x_label <- format(df_sub$datetime_posix, "%Y-%m-%d %H:%M")
    list(main = df_sub,
         o1 = if(input$osc_1 != "") load_data(input$osc_1) else NULL,
         o2 = if(input$osc_2 != "") load_data(input$osc_2) else NULL,
         o3 = if(input$osc_3 != "") load_data(input$osc_3) else NULL)
  })
  
  # デバッグサーバーの起動 (Reactiveを渡す)
  EW_Pro_DebugServer("audit_log", reactive({ loaded_data()$main }))
  
  output$mtf_plot <- renderPlotly({
    res <- loaded_data(); req(res$main)
    df_v <- res$main
    y_min <- min(df_v$Low, na.rm = TRUE); y_max <- max(df_v$High, na.rm = TRUE)
    y_pad <- (y_max - y_min) * 0.05
    
    # メインチャート描画 (1px黒枠・中空・片対数)
    p <- plot_ly(df_v, x = ~x_label, type="candlestick", 
                 open=~Open, high=~High, low=~Low, close=~Close, name="Main Price",
                 increasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)"),
                 decreasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)")) %>% 
      layout(xaxis = list(type = "category", title = "", tickangle = -45, gridcolor="#eee",
                          categoryorder = "array", categoryarray = ~x_label,
                          nticks = 10, rangeslider = list(visible = FALSE)),
             yaxis = list(type = "log", range = log10(c(y_min - y_pad, y_max + y_pad)), 
                          fixedrange = FALSE, gridcolor="#eee", title = "Price (Log Scale)"),
             plot_bgcolor = "white", paper_bgcolor = "white",
             showlegend = TRUE, legend = list(orientation = "h", x = 0, y = 1.1))
    
    # ZigZag描画 (MTF線形同期方式)
    if("ZigZag" %in% input$tools) {
      draw_zz <- function(plt, df_htf, name, color) {
        if(is.null(df_htf)) return(plt)
        df_zz_plot <- get_mtf_zigzag(df_htf, df_v, input$zz_pct)
        if(is.null(df_zz_plot)) return(plt)
        plt %>% add_lines(data = df_zz_plot, x = ~x_label, y = ~price, 
                          name = paste(basename(name), "ZZ"), 
                          line = list(color = color, width = 2, connectgaps = TRUE), 
                          inherit = FALSE)
      }
      p <- draw_zz(p, res$o1, input$osc_1, "#ff00ff")
      p <- draw_zz(p, res$o2, input$osc_2, "#00ffff")
      p <- draw_zz(p, res$o3, input$osc_3, "#ffa500")
    }
    
    # Fibonacciリトレースメント (視認性向上版)
    if("Fibonacci" %in% input$tools) {
      f_max <- y_max; f_min <- y_min
      levels <- c(0, 0.236, 0.382, 0.5, 0.618, 1)
      # 視認性が高く漆黒に映える「マリーンブルー」
      fib_color <- "rgba(0, 0, 128, 0.8)" 
      for(lvl in levels) {
        f_val <- 10^(log10(f_min) + (log10(f_max) - log10(f_min)) * lvl)
        p <- p %>% add_segments(x = df_v$x_label[1], xend = tail(df_v$x_label, 1),
                                y = f_val, yend = f_val,
                                line = list(color = fib_color, width = 1.5, dash = "dash"),
                                name = paste0("Fib ", round(lvl*100, 1), "%"),
                                showlegend = TRUE, inherit = FALSE) %>%
                   add_annotations(x = tail(df_v$x_label, 1), y = log10(f_val),
                                   text = paste0(round(lvl*100, 1), "%"),
                                   showarrow = FALSE, xanchor = "left", font = list(color = fib_color, size = 11))
      }
    }
    p
  })
}
shinyApp(ui, server)
