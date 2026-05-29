# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/EW_Pro_Server.R
# 【成功事例流用版】日時整合性エンジン・データ供給自動化・高速キャッシュ搭載
library(shiny)
library(plotly)
library(htmlwidgets)
library(shinyjs)
library(lubridate)

force_list <- function(x) {
  if (is.null(x)) return(list())
  if (!is.list(x)) return(as.list(x))
  return(x)
}

log_info <- function(msg) { cat(paste0("📢 [実況] ", msg, "\n")) }

# [重要] 日時整合性エンジン (実績のある手法: lubridate を採用)
normalize_data <- function(df) {
  if(is.null(df) || nrow(df) == 0) return(NULL)
  
  # 1. カラム名の標準化 (BOMクリーニング)
  names(df) <- gsub('^[^[:alnum:]\u4e00-\u9faf]+', '', names(df))
  names(df) <- gsub('["\']', '', names(df))
  nms <- names(df)
  log_info(paste0("📊 カラム解析: ", paste(nms, collapse=", ")))
  
  # 2. カラムマッピング (load_data_old.R の成功例を継承)
  date_col <- nms[grepl("日付|Date", nms, ignore.case=TRUE)][1]
  time_col <- nms[grepl("時間|Time", nms, ignore.case=TRUE)][1]
  open_col <- nms[grepl("始値|Open", nms, ignore.case=TRUE)][1]
  high_col <- nms[grepl("高値|High", nms, ignore.case=TRUE)][1]
  low_col  <- nms[grepl("安値|Low", nms, ignore.case=TRUE)][1]
  close_col <- nms[grepl("終値|Close", nms, ignore.case=TRUE)][1]

  # --- [SOP: 世界標準の多重パース流用 (独自加工を廃止)] ---
  if(!is.na(date_col) && !is.na(time_col)) {
    # [流用] そのまま結合。
    dt_str <- paste(as.character(df[[date_col]]), as.character(df[[time_col]]))
    log_info(paste0("🧪 パース前サンプル: ", dt_str[1]))
    
    # [流用] 金融データで実績のある orders セット (Slash, ISO8601, US/UK 形式を網羅)
    # ymd はスラッシュ形式 2021/1/4 を自動認識します
    df$DateTime <- parse_date_time(dt_str, 
                                 orders = c("Ymd HMS", "Ymd HM", "Ymd T", "mdY HM", "dmY HM", "YmdHMS", "ymd HM"), 
                                 quiet = TRUE)
    
    if(any(is.na(df$DateTime))) {
        log_info("⚠️ 一部の日時パースに失敗。補完処理を実行します...")
        # 失敗した場合のみ、日付部分だけを抽出してパース試行 (救済措置)
        d_only <- gsub(" .*", "", dt_str)
        df$DateTime[is.na(df$DateTime)] <- parse_date_time(d_only[is.na(df$DateTime)], orders = "Ymd", quiet = TRUE)
    }
    
    if(!any(is.na(df$DateTime))) {
      log_info(paste0("✅ 日時パース完了: ", format(df$DateTime[1], "%Y-%m-%d %H:%M")))
    } else {
      log_info(paste0("❌ [Error] 日時パースに失敗しました。サンプル: ", dt_str[1]))
    }
  }
  
  # --- [SOP 手順 5: 供給ラインの検証] ---
  df$始値 <- as.numeric(df[[open_col]])
  df$高値 <- as.numeric(df[[high_col]])
  df$安値 <- as.numeric(df[[low_col]])
  df$終値 <- as.numeric(df[[close_col]])
  
  valid_cols <- c("DateTime", "始値", "高値", "安値", "終値")
  df <- df[, valid_cols]
  df <- na.omit(df) # 規格外データの遮断
  
  if(nrow(df) > 0) {
    log_info(paste0("✅ データ供給ライン開通 (", nrow(df), " 行)"))
    return(df)
  }
  log_info("❌ [Error] データ供給ラインの開通に失敗。SOP手順を見直してください。")
  return(NULL)
}

server <- function(input, output, session) {
  # --- 🛡️ [サーバー稼働開始信号] ---
  # これがコンソールに出れば、配線は正常です。
  cat("\n----------------------------------------------\n")
  cat("🚀 [SYSTEM ACTIVE] サーバー関数が稼働を開始しました。\n")
  cat("----------------------------------------------\n")
  
  # 共通ログ関数
  log_info <- function(msg) { cat(paste0("📢 [実況] ", msg, "\n")) }
  
  # --- 🛡️ [データ供給ライン診断レポート (見える化)] ---
  cat("--- 🛡️ [データ供給ライン診断レポート] --- \n")
  # [SOP] 絶対パスの正規化を徹底
  root <- if(exists("PROJECT_ROOT")) PROJECT_ROOT else getwd()
  src_dir <- normalizePath(file.path(root, "tests", "test-data"), winslash = "/", mustWork = FALSE)
  
  if (dir.exists(src_dir)) {
    csv_files <- list.files(src_dir, pattern = "\\.csv$")
    cat(sprintf(" ✅ CSV供給源: 正常検出 (%d ファイル) -> %s\n", length(csv_files), src_dir))
  } else {
    cat(sprintf(" ❌ CSV供給源: 不在 -> %s\n", src_dir))
  }
  cat("----------------------------------------------\n\n")


  # --- 1. データ読み込み関数 ---
  準備チャートの読み込み <- function(file_name) {
    dst_dir <- if(exists("DATA_DIR")) DATA_DIR else "./data_cache"
    # [SOP] 関数内でも絶対パス正規化を徹底
    root <- if(exists("PROJECT_ROOT")) PROJECT_ROOT else getwd()
    src_dir <- normalizePath(file.path(root, "tests", "test-data"), winslash = "/", mustWork = FALSE)
    
    rds_name <- if(grepl("\\.rds$", file_name)) file_name else sub("\\.csv$", ".rds", file_name)
    path_rds <- file.path(dst_dir, rds_name)
    
    if(file.exists(path_rds)) {
      log_info(paste0("キャッシュ(RDS)を高速ロード: ", rds_name))
      return(readRDS(path_rds))
    }
    
    csv_name <- if(grepl("\\.csv$", file_name)) file_name else sub("\\.rds$", ".csv", file_name)
    path_csv <- file.path(src_dir, csv_name)
    
    if(file.exists(path_csv)) {
      log_info(paste0("📢 新規CSVの解析開始: ", csv_name))
      # Windowsのパス形式に配慮した読み込み
      df <- read.csv(path_csv, check.names=FALSE, stringsAsFactors=FALSE, fileEncoding="UTF-8-BOM")
      df <- normalize_data(df)
      if(!is.null(df)) {
        if(!dir.exists(dst_dir)) dir.create(dst_dir, recursive=TRUE)
        saveRDS(df, path_rds)
      }
      return(df)
    }
    return(NULL)
  }

  # --- 2. リアクティブ値と自動更新 ---
  stored_shapes <- reactiveVal(list())
  stored_annotations <- reactiveVal(list())
  active_tool <- reactiveVal("pan")
  
  # [SOP] 絶対パス完全正規化による供給ラインの接続
  observe({
    # global.RのPROJECT_ROOTを使用するか、カレントから絶対パスを生成
    root <- if(exists("PROJECT_ROOT")) PROJECT_ROOT else getwd()
    src_dir <- normalizePath(file.path(root, "tests", "test-data"), winslash = "/", mustWork = FALSE)
    
    csv_f <- list.files(src_dir, pattern = "\\.csv$")
    
    if(length(csv_f) > 0) {
      log_info(paste0("📝 [絶対パス固定] 供給ライン接続: ", src_dir))
      # 初回起動時、またはリストが空の場合に更新
      updateSelectInput(session, "data_high", choices = csv_f, selected = csv_f[1])
      updateSelectInput(session, "data_low", choices = csv_f, selected = csv_f[1])
    } else {
      log_info(paste0("❌ [CRITICAL] ファイル不在。実態パス: ", src_dir))
    }
  })


  data_reactive <- reactive({
    mode <- input$display_mode
    name <- if(mode == "上位") input$data_high else input$data_low
    req(name)
    準備チャートの読み込み(name)
  })

  # --- 3. チャート描画 (実績のある Plotly 設定) ---
  output$main_chart <- renderPlotly({
    df <- data_reactive()
    req(df)
    
    plot_ly(df, x = ~DateTime, type = "candlestick",
            open = ~始値, high = ~高値, low = ~安値, close = ~終値,
            increasing = list(line = list(color = "#d9534f"), fillcolor = "#d9534f"),
            decreasing = list(line = list(color = "#5cb85c"), fillcolor = "#5cb85c")) %>% 
      layout(
        xaxis = list(type = "date", rangeslider = list(visible = FALSE)),
        yaxis = list(title = "Price"),
        dragmode = "pan",
        shapes = stored_shapes(),
        annotations = stored_annotations()
      )
  })

  # --- 4. ツール/ボタン処理 (実績のある配線) ---
  observeEvent(input$btn_pan, { active_tool("pan") })
  observeEvent(input$btn_line, { active_tool("line") })
  observeEvent(input$btn_hline, { active_tool("hline") })
  observeEvent(input$btn_vline, { active_tool("vline") })
  observeEvent(input$btn_rect, { active_tool("rect") })
  observeEvent(input$btn_circle, { active_tool("circle") })
  observeEvent(input$btn_tri, { 
    active_tool("tri")
    session$sendCustomMessage("js_add_triangle", list(color=input$style_color, width=as.numeric(input$style_width)))
  })
  observeEvent(input$btn_text, { active_tool("text") })
  observeEvent(input$btn_channel, { active_tool("channel") })
  
  observeEvent(input$btn_clear, {
    stored_shapes(list()); stored_annotations(list())
    plotlyProxy("main_chart", session) %>% plotlyProxyInvoke("relayout", list(shapes = list(), annotations = list()))
  })

  # --- [診断レポート解決策: 欠落ボタンの配線 (SOP)] ---
  observeEvent(input$btn_close_full, { shinyjs::runjs("window.close();") }) # 全画面を閉じる
  observeEvent(input$btn_undo, { log_info("戻す(Undo)ボタンが押されました") })
  observeEvent(input$btn_redo, { log_info("進む(Redo)ボタンが押されました") })
  observeEvent(input$btn_reset, {
    # 軸の自動調整（表示リセット）
    plotlyProxy("main_chart", session) %>% 
      plotlyProxyInvoke("relayout", list(xaxis = list(autorange = TRUE), yaxis = list(autorange = TRUE)))
  })

  observeEvent(input$sync_shapes_json, {
    req(input$sync_shapes_json)
    stored_shapes(force_list(jsonlite::fromJSON(input$sync_shapes_json, simplifyVector = FALSE)))
  }, ignoreNULL = FALSE)

  observeEvent(input$sync_annotations_json, {
    req(input$sync_annotations_json)
    stored_annotations(force_list(jsonlite::fromJSON(input$sync_annotations_json, simplifyVector = FALSE)))
  }, ignoreNULL = FALSE)

  observe({
    tool <- active_tool()
    session$sendCustomMessage("set_js_tool", tool)
    target_mode <- switch(tool, "pan"="pan", "line"="drawline", "hline"="drawline", "vline"="drawline", "channel"="drawline", "rect"="drawrect", "circle"="drawcircle", "pan")
    plotlyProxy("main_chart", session) %>% plotlyProxyInvoke("relayout", list(dragmode = target_mode))
  })

  output$status_ui <- renderUI({
    div(class = "status-box", paste0("状況：【", active_tool(), "モード】 データ供給中"))
  })
}
