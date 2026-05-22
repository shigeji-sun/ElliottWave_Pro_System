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

  # 3. 日時統合 (スラッシュ/秒なし/ISO8601等、あらゆる不整合を自動パース)
  if(!is.na(date_col) && !is.na(time_col)) {
    dt_str <- paste(as.character(df[[date_col]]), as.character(df[[time_col]]))
    # 実績のある orders セットで自動判別
    df$DateTime <- parse_date_time(dt_str, orders = c("Ymd HM", "Ymd HMS", "Ymd T", "mdY HM"))
    
    if(any(is.na(df$DateTime))) {
        log_info("⚠️ 一部の日時パースに失敗。補完を試みます...")
        # 2021/1/4 形式のパース再試行
        df$DateTime[is.na(df$DateTime)] <- as.POSIXct(dt_str[is.na(df$DateTime)], format="%Y/%m/%d %H:%M", tz="UTC")
    }
    log_info(paste0("✅ 日時合体成功: ", format(df$DateTime[1], "%Y-%m-%d %H:%M")))
  }
  
  # 4. 数値列の統一と欠損除外
  df$始値 <- as.numeric(df[[open_col]])
  df$高値 <- as.numeric(df[[high_col]])
  df$安値 <- as.numeric(df[[low_col]])
  df$終値 <- as.numeric(df[[close_col]])
  
  valid_cols <- c("DateTime", "始値", "高値", "安値", "終値")
  df <- df[, valid_cols]
  df <- na.omit(df)
  
  if(nrow(df) > 0) {
    log_info(paste0("✅ データ供給ライン開通 (", nrow(df), " 行)"))
    return(df)
  }
  return(NULL)
}

server <- function(input, output, session) {
  
  # --- 🛡️ [データ供給ライン診断レポート (見える化)] ---
  cat("\n--- 🛡️ [データ供給ライン診断レポート] --- \n")
  src_dir <- if(exists("CSV_SOURCE")) CSV_SOURCE else file.path(getwd(), "tests", "test-data")
  
  if (dir.exists(src_dir)) {
    csv_files <- list.files(src_dir, pattern = "\\.csv$")
    cat(sprintf(" ✅ CSV供給源: 正常検出 (%d ファイル) -> %s\n", length(csv_files), src_dir))
  } else {
    cat(sprintf(" ❌ CSV供給源: フォルダ不在 -> %s\n", src_dir))
    cat("      >> 【不具合】: チャートデータが見当たりません。\n")
    cat("      >> 【解決策】: tests/test-data フォルダにCSVを配置してください。\n")
  }
  cat("----------------------------------------------\n\n")

  # --- 1. データ読み込み関数 ---
  準備チャートの読み込み <- function(file_name) {
    dst_dir <- if(exists("DATA_DIR")) DATA_DIR else "./data_cache"
    src_dir <- if(exists("CSV_SOURCE")) CSV_SOURCE else file.path(getwd(), "tests", "test-data")
    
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
  
  observe({
    src_dir <- if(exists("CSV_SOURCE")) CSV_SOURCE else file.path(getwd(), "tests", "test-data")
    csv_f <- if(dir.exists(src_dir)) list.files(src_dir, pattern = "\\.csv$") else c()
    if(length(csv_f) > 0) {
      log_info(paste0("📝 ドロップダウンを更新: ", length(csv_f), "件のCSVを検出"))
      updateSelectInput(session, "data_high", choices = csv_f, selected = csv_f[1])
      updateSelectInput(session, "data_low", choices = csv_f, selected = csv_f[1])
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
