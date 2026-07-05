# C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/app.R
# v8.99 [Production Core: Fixed layout, Clean Aesthetics, Zoom Default 150]

options(shiny.autoload.r = FALSE, warn = -1)
library(shiny); library(plotly); library(dplyr); library(lubridate); library(TTR); library(tidyr)

# 自作関数の強制ダイレクト読み込み
sys.source("R/load_data.R", envir = environment())
sys.source("R/wave_logic.R", envir = environment())

ui <- fluidPage(
  tags$head(tags$style(HTML("body{background:#f8f9fa;font-family:consolas;font-size:12px;} .well{background:#fff;padding:10px; border:1px solid #ccc;}"))),
  titlePanel(tags$b("Elliottwave Pro v8.99")),
  sidebarLayout(
    sidebarPanel(width = 3,
                 wellPanel(
                   div(style="display:flex; gap:4px;", 
                       actionButton("home","🏠 HOME",class="btn-info",style="flex:1"),
                       actionButton("undo","↩️ 戻す",class="btn-warning",style="flex:1")),
                   hr(),
                   radioButtons("draw_mode", "作図/モード", inline=TRUE, choices = c("移動"="zoom","トレンド"="drawline","文字"="text","削除"="delete")),
                   fluidRow(
                     column(6, selectInput("l_color","色",choices=c("橙"="#FFA500","赤"="#FF0000","黒"="#000000","青"="#0000FF"))),
                     column(6, selectInput("l_width","太さ",choices=c(1,2,3,5)))
                   ),
                   textInput("t_input","文字スタンプ",value="1"), checkboxInput("t_bold","太字(B)",value=FALSE),
                   hr(),
                   sliderInput("zz_pct_1", "感度A %", 0.1, 10, 3, 0.1), 
                   sliderInput("zz_pct_2", "感度B %", 0.1, 10, 1, 0.1),
                   actionButton("run", "🚀 解析実行", class="btn-primary", style="width:100%; font-weight:bold;"),
                   hr(),
                   selectInput("file_m", "メイン (Y1):", choices = NULL),
                   selectInput("file_o", "重ね書き (Y2):", choices = NULL)
                 )
    ),
    mainPanel(width = 9,
              tabsetPanel(
                tabPanel("📈 チャート解析", plotlyOutput("main_plot", height = "780px")),
                tabPanel("🛡️ 監査ボード",
                         h4("📊 統合監査レポート"), tableOutput("audit_report"),
                         h4("🌲 階層構造図"), verbatimTextOutput("audit_tree"),
                         h4("📑 監査ログ"), tableOutput("audit_log")
                )
              )
    )
  )
)

server <- function(input, output, session) {
  user_sh <- reactiveVal(if(file.exists("user_drawings.rds")) readRDS("user_drawings.rds") else list())
  user_tx <- reactiveVal(if(file.exists("user_texts.rds")) readRDS("user_texts.rds") else list())
  
  observe({
    cat("\n=== [DEBUG] ファイル選別＆ソート開始 ===\n")
    paths_to_try <- c("tests/test_data", "test/test-data", "test_data", "C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/tests/test_data")
    # 探索をすべてやめ、画像通りの正しいフォルダだけをストレートに見に行きます
    detected_dir <- "tests/test-data"
    fs <- list.files(path = detected_dir, pattern = "\\.rds$", full.names = TRUE, recursive = FALSE)
    if (length(fs) > 0) {
      # 1. ファイル名からソート順（分換算）を計算
      file_names <- basename(fs)
      sort_minutes <- sapply(file_names, function(x) {
        num <- as.numeric(gsub("[^0-9]", "", x))
        if (is.na(num)) num <- 9999
        if (grepl("hour|h", x, ignore.case = TRUE)) return(num * 60) else return(num)
      })
      fs <- fs[order(sort_minutes)]
      
      cat("[💡確定]", detected_dir, "から選別・ソート後のファイル数:", length(fs), "個をUIに反映します。\n")
      
      # 2. 画面の表示名（見た目）を「1min」や「5min」のような純粋な名前だけに統一
      clean_names <- gsub("\\.csv_.*\\.rds$|\\.csv\\.rds$|\\.rds$", "", basename(fs), ignore.case = TRUE)
      
      # さらに細かなバージョン表記（_v9_utc_final 等）も削って「1min」等に統一
      clean_names <- gsub("(_v[0-9]+|_[a-z_]+)+$", "", clean_names, ignore.case = TRUE)
      
      # いったん選択肢のリストを組み立てる
      choices_list <- setNames(fs, clean_names)
      
      # =================================================================
      # ★【最高精度の修正】画面に表示される「見た目の名前」からノイズを完全に消し去ります
      # =================================================================
      # 画面上の名前（names）が「1mini」または「1mini.csv」または「1min.csv」になっているものを完全に除外
      bad_display_names <- names(choices_list) %in% c("1mini", "1mini.csv", "1min.csv")
      choices_list <- choices_list[!bad_display_names]
      
      # 3. 画面表示名（1min等）のダブりを完全に除去し、純粋な1つの「1min」だけに絞り込みます
      choices_list <- choices_list[!duplicated(names(choices_list))]
      
      # 割り当て処理（元からある処理）
      choices_list_o <- c("なし" = "", choices_list)
      updateSelectInput(session, "file_m", choices = choices_list)
      updateSelectInput(session, "file_o", choices = choices_list_o)
      
    } else {
      cat("[❌警告] 表示できるファイルがありません。\n")
      updateSelectInput(session, "file_m", choices = c("※ファイルなし" = ""))
      updateSelectInput(session, "file_o", choices = c("なし" = ""))
    }
    cat("===================================\n\n")
  })   
  res_data <- eventReactive(input$run, {
    req(input$file_m)
    if(input$file_m == "" || grepl("^※", input$file_m)) return(NULL)
    d1 <- load_data(input$file_m)
    if(is.null(d1) || nrow(d1) == 0) return(NULL)
    
    d1$rsi <- TTR::RSI(d1$close, n=14)
    zz1 <- TTR::ZigZag(d1[,c("High","Low")], change=input$zz_pct_1, percent=TRUE)
    zz2 <- TTR::ZigZag(d1[,c("High","Low")], change=input$zz_pct_2, percent=TRUE)
    d1$zz1 <- zz1; d1$zz2 <- zz2
    
    wave_res <- calculate_elliott_analysis(d1, zz1)
    audit_res <- generate_audit_data(d1)
    
    if(!is.null(input$file_o) && input$file_o != "") {
      d2 <- load_data(input$file_o)
      if(!is.null(d2) && nrow(d2) > 0 && "datetime_posix" %in% names(d2)) {
        d2_sub <- d2 %>% dplyr::select(datetime_posix, O2=open, H2=High, L2=Low, C2=close)
        d1 <- d1 %>% dplyr::left_join(d2_sub, by="datetime_posix")
      }
    }
    list(df = d1, wave = wave_res, audit = audit_res)
  })
  
  output$main_plot <- renderPlotly({
    res <- res_data(); req(res)
    df <- res$df; req(df); req(nrow(df) > 0)
    df$datetime_posix <- as.POSIXct(df$datetime_posix)
    
    # 枠線黒・本体完全透明（白抜き）の極細ローソク足
    p <- plot_ly(df, x = ~datetime_posix, type = "candlestick", 
                 open = ~open, high = ~High, low = ~Low, close = ~close, name = "Main",
                 increasing = list(line = list(color = "#000000", width = 0.5), fillcolor = "rgba(0,0,0,0)"),
                 decreasing = list(line = list(color = "#000000", width = 0.5), fillcolor = "rgba(0,0,0,0)"))
    
    if ("O2" %in% names(df) && !all(is.na(df$O2))) {
      p <- p %>% add_trace(open = ~O2, high = ~H2, low = ~L2, close = ~C2, type = "candlestick", yaxis = "y2", name = "Overlay",
                           increasing = list(line = list(color = "rgba(255,0,0,0.3)", width = 0.5), fillcolor = "rgba(0,0,0,0)"),
                           decreasing = list(line = list(color = "rgba(255,0,0,0.3)", width = 0.5), fillcolor = "rgba(0,0,0,0)"))
    }
    
    if ("zz1" %in% names(df)) { p <- p %>% add_lines(y = ~zz1, name = "ZZ-A", line = list(color = "rgba(218, 112, 214, 0.4)", width = 1), connectgaps = TRUE) }
    if ("zz2" %in% names(df)) { p <- p %>% add_lines(y = ~zz2, name = "ZZ-B", line = list(color = "rgba(0, 206, 209, 0.4)", width = 0.7, dash = "dot"), connectgaps = TRUE) }
    
    if (!is.null(res$wave) && nrow(res$wave) > 0) {
      valid_wave <- res$wave[res$wave$idx <= nrow(df), ]
      if (nrow(valid_wave) > 0) {
        p <- p %>% add_text(x = df$datetime_posix[valid_wave$idx], y = valid_wave$price, text = valid_wave$label, 
                            font = list(color = "rgba(0, 0, 255, 0.8)", size = 9, weight = "bold"), name = "Wave Label")
      }
    }
    
    if (!"rsi" %in% names(df) || all(is.na(df$rsi))) df$rsi <- 50
    p_rsi <- plot_ly(df, x = ~datetime_posix, y = ~rsi, type = "scatter", mode = "lines", 
                     name = "RSI", line = list(color = "rgba(128, 0, 128, 0.5)", width = 1)) %>% 
      layout(yaxis = list(title = "RSI", range = c(0, 100)))
    
    # 【間隔拡張】初期表示を「直近150本」に強制ズーム
    num_rows <- nrow(df)
    zoom_start <- df$datetime_posix[max(1, num_rows - 150)] 
    zoom_end <- df$datetime_posix[num_rows]                 
    
    subplot(p, p_rsi, nrows = 2, heights = c(0.7, 0.3), shareX = TRUE) %>%
      layout(source = "EW_v8.98", dragmode = input$draw_mode, 
             yaxis = list(type = "log", title = "Price (Log)"), 
             yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE),
             xaxis = list(rangeslider = list(visible = FALSE), range = c(zoom_start, zoom_end))) %>% 
      event_register("plotly_click")
  })
  
  output$audit_report <- renderTable({ res <- res_data(); req(res); res$audit })
}

shinyApp(ui, server)