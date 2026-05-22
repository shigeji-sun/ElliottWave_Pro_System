# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/EW_Pro_Server.R
# 【最終版】監査パス整合・データ供給自動化・高速キャッシュ・デバッグ診断搭載
library(shiny)
library(plotly)
library(htmlwidgets)
library(shinyjs)

force_list <- function(x) {
  if (is.null(x)) return(list())
  if (!is.list(x)) return(as.list(x))
  return(x)
}

log_info <- function(msg) { cat(paste0("📢 [実況] ", msg, "\n")) }

# [重要] 日時合体エンジン
normalize_data <- function(df) {
  if(is.null(df)) return(NULL)
  nms <- names(df)
  if("日付" %in% nms && "時間" %in% nms) {
    # 2021-01-04T00:00:00Z と 1899-12-31T16:30:00Z を合成
    d_part <- substr(as.character(df$日付), 1, 10)
    t_part <- substr(as.character(df$時間), 12, 19)
    df$DateTime <- as.POSIXct(paste(d_part, t_part), format="%Y-%m-%d %H:%M:%S", tz="UTC")
  }
  if("Open" %in% nms) names(df)[nms == "Open"] <- "始値"
  if("High" %in% nms) names(df)[nms == "High"] <- "高値"
  if("Low" %in% nms) names(df)[nms == "Low"] <- "安値"
  if("Close" %in% nms) names(df)[nms == "Close"] <- "終値"
  df <- df[, names(df) %in% c("DateTime", "始値", "高値", "安値", "終値", "出来高")]
  return(df)
}

server <- function(input, output, session) {
  
  # --- 1. デバッグ実行結果内への「不具合原因」表示 ---
  cat("\n--- 🛡️ [データ供給ライン診断レポート] --- \n")
  # global.R の定義をチェック
  csv_src <- if(exists("PROJECT_ROOT")) file.path(PROJECT_ROOT, "tests", "test-data") else "./tests/test-data"
  cache_dst <- if(exists("DATA_DIR")) DATA_DIR else "./data_cache"
  
  # A. CSVフォルダの診断
  if (dir.exists(csv_src)) {
    csv_count <- length(list.files(csv_src, pattern = "\\.csv$"))
    cat(sprintf(" ✅ CSV Source: 正常検出 (%d ファイル存在) -> %s\n", csv_count, csv_src))
  } else {
    cat(sprintf(" ❌ CSV Source: フォルダ不在! (不具合の原因: global.Rのパスが実態とズレています) -> %s\n", csv_src))
  }
  
  # B. キャッシュフォルダの診断
  if (dir.exists(cache_dst)) {
    cat(sprintf(" ✅ Cache Dest: 正常検出 (メモリ節約用) -> %s\n", cache_dst))
  } else {
    cat(sprintf(" ⚠️ Cache Dest: フォルダ不在。初回実行時に自動作成します。 -> %s\n", cache_dst))
  }
  cat("----------------------------------------\n\n")

  # --- 2. データ読み込み (1回目変換保存・2回目以降RDS利用) ---
  準備チャートの読み込み <- function(file_name) {
    dst_dir <- if(exists("DATA_DIR")) DATA_DIR else "./data_cache"
    src_dir <- if(exists("PROJECT_ROOT")) file.path(PROJECT_ROOT, "tests", "test-data") else "./tests/test-data"
    
    rds_name <- if(grepl("\\.rds$", file_name)) file_name else sub("\\.csv$", ".rds", file_name)
    path_rds <- file.path(dst_dir, rds_name)
    
    # [節約] 2回目以降はRDSからロード
    if(file.exists(path_rds)) {
      log_info(paste0("最適化済みデータを高速ロード(メモリ節約): ", rds_name))
      return(readRDS(path_rds))
    }
    
    # [変換] 1回目はCSVから
    csv_name <- if(grepl("\\.csv$", file_name)) file_name else sub("\\.rds$", ".csv", file_name)
    path_csv <- file.path(src_dir, csv_name)
    
    if(file.exists(path_csv)) {
      log_info(paste0("📢 初回読み込み・最適化保存を開始: ", csv_name))
      m_before <- sum(gc()[,2])
      df <- read.csv(path_csv, check.names=FALSE, stringsAsFactors=FALSE, fileEncoding="UTF-8-BOM")
      df <- normalize_data(df)
      invisible(gc())
      m_after <- sum(gc()[,2]); m_freed <- max(0, m_before - m_after)
      log_info(sprintf("📢 [メモリ管理] 変換完了。%.2f MB を解放しました。", m_freed))
      
      if(!dir.exists(dst_dir)) dir.create(dst_dir, recursive=TRUE)
      saveRDS(df, path_rds) # 次回のために保存
      return(df)
    }
    return(NULL)
  }

  stored_shapes <- reactiveVal(list())
  stored_annotations <- reactiveVal(list())
  active_tool <- reactiveVal("pan")
  ignore_next_sync <- reactiveVal(FALSE)
  
  # 監査エンジン連動
  observeEvent(input$sync_shapes_json, {
    if (ignore_next_sync()) { ignore_next_sync(FALSE); return() }
    req(input$sync_shapes_json)
    stored_shapes(force_list(jsonlite::fromJSON(input$sync_shapes_json, simplifyVector = FALSE)))
  }, ignoreNULL = FALSE)

  observeEvent(input$sync_annotations_json, {
    req(input$sync_annotations_json)
    stored_annotations(force_list(jsonlite::fromJSON(input$sync_annotations_json, simplifyVector = FALSE)))
  }, ignoreNULL = FALSE)

  # 全ボタン受皿
  observeEvent(input$btn_pan, { active_tool("pan") })
  observeEvent(input$btn_line, { active_tool("line") })
  observeEvent(input$btn_hline, { active_tool("hline") })
  observeEvent(input$btn_vline, { active_tool("vline") })
  observeEvent(input$btn_rect, { active_tool("rect") })
  observeEvent(input$btn_circle, { active_tool("circle") })
  observeEvent(input$btn_tri, { active_tool("tri") })
  observeEvent(input$btn_text, { active_tool("text") })
  observeEvent(input$btn_channel, { active_tool("channel") })
  observeEvent(input$btn_undo, { log_info("Undo") })
  observeEvent(input$btn_redo, { log_info("Redo") })
  observeEvent(input$btn_clear, { stored_shapes(list()); stored_annotations(list()) })
  observeEvent(input$btn_close_full, { log_info("Close") })
  observeEvent(input$btn_reset, { log_info("Reset") })

  # --- 5. チャート描画部 ---
  output$main_chart <- renderPlotly({
    df <- data_reactive(); req(df)
    plot_ly(df, x = ~DateTime, type = "candlestick",
            open = ~始値, high = ~高値, low = ~安値, close = ~終値,
            increasing = list(line = list(color = "black"), fillcolor = "black"),
            decreasing = list(line = list(color = "black"), fillcolor = "black")) %>% 
      layout(xaxis = list(type = "date", rangeslider = list(visible = FALSE)),
             yaxis = list(title = "価格"), dragmode = "pan")
  })

  observe({
    dst_dir <- if(exists("DATA_DIR")) DATA_DIR else "./data_cache"
    src_dir <- if(exists("PROJECT_ROOT")) file.path(PROJECT_ROOT, "tests", "test-data") else "./tests/test-data"
    rds_f <- if(dir.exists(dst_dir)) list.files(dst_dir, pattern = "\\.rds$") else c()
    csv_f <- if(dir.exists(src_dir)) list.files(src_dir, pattern = "\\.csv$") else c()
    all_f <- unique(c(rds_f, csv_f))
    if(length(all_f) > 0) {
      updateSelectInput(session, "data_high", choices = all_f, selected = all_f[1])
      updateSelectInput(session, "data_low", choices = all_f, selected = all_f[1])
    }
  })

  data_reactive <- reactive({
    mode <- input$display_mode
    name <- if(mode == "上位") input$data_high else input$data_low
    req(name)
    準備チャートの読み込み(name)
  })

  observe({
    tool <- active_tool()
    target_mode <- switch(tool, "line"="drawline", "hline"="drawline", "vline"="drawline", "channel"="drawline", "rect"="drawrect", "circle"="drawcircle", "pan")
    session$sendCustomMessage("set_js_tool", tool)
    newshape_cfg <- list(line = list(color=input$style_color, width=as.numeric(input$style_width)))
    plotlyProxy("main_chart", session) %>% plotlyProxyInvoke("relayout", list(dragmode = target_mode, newshape = newshape_cfg))
  })

  output$status_ui <- renderUI({
    div(class = "status-box", paste0("状況：【", active_tool(), "モード】 診断完了"))
  })
}
