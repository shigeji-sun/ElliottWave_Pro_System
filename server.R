# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/server.R
library(shiny)
library(plotly)
library(htmlwidgets)
library(shinyjs)

# [プロ仕様] 強制リスト化ロジック (落ちないための守護神)
force_list <- function(x) {
  if (is.null(x)) return(list())
  if (!is.list(x)) return(as.list(x))
  return(x)
}

log_info <- function(msg) {
  cat(paste0("📢 [実況] ", msg, "\n"))
}

server <- function(input, output, session) {
  
  # --- 1. データ・ファイル管理 ---
  stored_shapes <- reactiveVal(list())
  stored_annotations <- reactiveVal(list())
  active_tool <- reactiveVal("pan")
  ignore_next_sync <- reactiveVal(FALSE)
  
  # ファイルリスト更新 (C:/Users/user/Desktop/test8/debugTool8/data_cache)
  observe({
    files <- list.files("C:/Users/user/Desktop/test8/debugTool8/data_cache", pattern = "\\.rds$")
    updateSelectInput(session, "data_high", choices = files, selected = if("30min.rds" %in% files) "30min.rds" else NULL)
    updateSelectInput(session, "data_low", choices = files, selected = if("1min.rds" %in% files) "1min.rds" else NULL)
  })
  
  data_reactive <- reactive({
    file <- if(input$display_mode == "上位") input$data_high else input$data_low
    req(file)
    path <- file.path("C:/Users/user/Desktop/test8/debugTool8/data_cache", file)
    if(file.exists(path)) {
      log_info(paste0("データをロードしました: ", file))
      readRDS(path)
    } else NULL
  })
  
  # --- 2. チャート反映 ---
  observe({
    df <- data_reactive(); req(df)
    user_s <- stored_shapes()
    user_a <- stored_annotations()
    
    # 波動解析(ZigZag)との連動
    zz_s <- if(input$auto_wave && exists("calculate_zigzag_shapes")) calculate_zigzag_shapes(df) else list()
    
    ignore_next_sync(TRUE)
    plotlyProxy("main_chart", session) %>% 
      plotlyProxyInvoke("relayout", list(shapes = c(user_s, zz_s), annotations = user_a))
  })

  # --- 3. JSON同期・プロ仕様ロジック (水平・鉛直・平行線) ---
  observeEvent(input$sync_shapes_json, {
    if (ignore_next_sync()) { ignore_next_sync(FALSE); return() }
    req(input$sync_shapes_json)
    
    raw <- jsonlite::fromJSON(input$sync_shapes_json, simplifyVector = FALSE)
    raw <- force_list(raw)
    shapes <- Filter(function(s) is.null(s$is_zigzag) || !s$is_zigzag, raw)
    
    # 新規描画の検出とプロ仕様の拘束 (ブロック 1：基本性能)
    if (length(shapes) > length(stored_shapes())) {
      new_idx <- length(shapes)
      sh <- shapes[[new_idx]]
      
      # [プロ仕様] 水平線の全幅拘束 (MT4 OBJ_HLINE 準拠)
      if(active_tool() == "hline" && (!is.null(sh$type) && sh$type == "line")) {
        shapes[[new_idx]]$xref <- "paper"
        shapes[[new_idx]]$x0 <- 0
        shapes[[new_idx]]$x1 <- 1
        log_info("➔ [拘束確定] 水平線をMT4仕様(全幅)へ強制拡張しました")
      }
      
      # [プロ仕様] 垂直線の全幅拘束 (MT4 OBJ_VLINE 準拠)
      if(active_tool() == "vline" && (!is.null(sh$type) && sh$type == "line")) {
        shapes[[new_idx]]$yref <- "paper"
        shapes[[new_idx]]$y0 <- 0
        shapes[[new_idx]]$y1 <- 1
        log_info("➔ [拘束確定] 垂直線をMT4仕様(天地貫通)へ強制拡張しました")
      }
      
      # 矩形・円の確定実況
      if(active_tool() %in% c("rect", "circle")) {
        log_info(paste0("➔ [確定] 新しいオブジェクト [", active_tool(), "] をリストに登録しました"))
      }

      # [プロ仕様] 平行線 (Channel) の自動生成ロジック (復旧・強化)
      if(active_tool() == "channel" && (!is.null(sh$type) && sh$type == "line")) {
        c2 <- sh
        # 相対オフセット計算 (表示範囲の5%分を平行移動)
        y_offset <- (sh$y1 - sh$y0) * 0.05 
        if(y_offset == 0) y_offset <- sh$y0 * 0.01 
        c2$y0 <- sh$y0 + y_offset
        c2$y1 <- sh$y1 + y_offset
        shapes <- c(shapes, list(c2))
        log_info("➔ [自動生成] 平行線 (Channel) を MT4 互換ロジックで作成しました")
      }
    }
    
    if (!identical(shapes, stored_shapes())) {
      stored_shapes(shapes)
      if(exists("save_drawings")) save_drawings(shapes, stored_annotations())
    }
  }, ignoreNULL = FALSE)

  observeEvent(input$sync_annotations_json, {
    req(input$sync_annotations_json)
    annos <- jsonlite::fromJSON(input$sync_annotations_json, simplifyVector = FALSE)
    if(!identical(annos, stored_annotations())) {
      stored_annotations(annos)
      if(exists("save_drawings")) save_drawings(stored_shapes(), annos)
    }
  })

  # --- 4. ツール切り替え・実況配線 ---
  observe({
    tool <- active_tool()
    target_mode <- switch(tool, 
      "line" = "drawline", "hline" = "drawline", "vline" = "drawline", "channel" = "drawline",
      "rect" = "drawrect", "circle" = "drawcircle", "tri" = "pan", "text" = "pan",
      "pan")
    
    session$sendCustomMessage("set_js_tool", tool)
    newshape_cfg <- list(line = list(color=input$style_color, width=as.numeric(input$style_width)))
    
    plotlyProxy("main_chart", session) %>% 
      plotlyProxyInvoke("relayout", list(dragmode = target_mode, newshape = newshape_cfg))
  })

  # 実況ログ配線
  observeEvent(input$btn_pan, { active_tool("pan"); log_info("ツールを [panモード] に切り替えました") })
  observeEvent(input$btn_line, { active_tool("line"); log_info("ツールを [トレンド線モード] に切り替えました") })
  observeEvent(input$btn_hline, { active_tool("hline"); log_info("ツールを [水平線モード] に切り替えました") })
  observeEvent(input$btn_vline, { active_tool("vline"); log_info("ツールを [垂直線モード] に切り替えました") })
  observeEvent(input$btn_channel, { active_tool("channel"); log_info("ツールを [平行線モード] に切り替えました") })
  observeEvent(input$btn_rect, { active_tool("rect"); log_info("ツールを [矩形モード] に切り替えました") })
  observeEvent(input$btn_circle, { active_tool("circle"); log_info("ツールを [円モード] に切り替えました") })
  observeEvent(input$btn_tri, { 
    active_tool("tri")
    log_info("ツールを [三角形モード] に切り替えました")
    session$sendCustomMessage("js_add_triangle", list(color=input$style_color, width=as.numeric(input$style_width)))
  })
  observeEvent(input$btn_text, { active_tool("text"); log_info("ツールを [文字配置モード] に切り替えました") })
  
  observeEvent(input$btn_clear, { 
    stored_shapes(list()); stored_annotations(list())
    log_info("全ての描画を消去しました")
  })

  # --- 5. チャート本体 ---
  output$main_chart <- renderPlotly({
    df <- data_reactive(); req(df)
    plot_ly(df, x = ~DateTime, type = "candlestick",
            open = ~始値, high = ~高値, low = ~安値, close = ~終値,
            increasing = list(line = list(color = "black"), fillcolor = "black"),
            decreasing = list(line = list(color = "black"), fillcolor = "black")) %>% 
      layout(xaxis = list(type = "date", rangeslider = list(visible = FALSE)),
             yaxis = list(type = "log", title = "価格"),
             dragmode = "pan")
  })
  
  output$status_ui <- renderUI({
    div(class = "status-box", paste0("状況：【", active_tool(), "モード】 準備完了"))
  })
}
