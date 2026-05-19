# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/server.R
library(shiny)
library(plotly)
library(htmlwidgets)
library(shinyjs)

if (file.exists(file.path("R", "drawing_tools.R"))) {
  source(file.path("R", "drawing_tools.R"), local = TRUE)
}

# クラッシュ保護の盾（診断 Step D-4）
force_list <- function(x) {
  if (is.null(x)) return(list())
  if (is.list(x)) return(lapply(x, force_list))
  if (is.vector(x) && !is.null(names(x))) return(as.list(x))
  return(x)
}

server <- function(input, output, session) {
  if (!exists("DATA_DIR")) DATA_DIR <- "C:/Users/user/Desktop/test8/debugTool8/data_cache"

  stored_shapes <- reactiveVal(list())
  stored_annotations <- reactiveVal(list())
  undo_stack <- reactiveVal(list())
  redo_stack <- reactiveVal(list())
  active_tool <- reactiveVal("pan")
  ignore_next_sync <- reactiveVal(FALSE)

  # --- データ永続化 (save_drawings) ---
  save_drawings <- function(shapes, annos) {
    # 修正：将来的にファイル保存機能を実装予定。現在はメモリ保持のみ。
    # log_info("永続化レイヤー: 正常終了")
  }

  # 実況中継ログ出力関数
  log_info <- function(msg, data = NULL) {
    cat(paste0("\n📢 [Rサーバー実況] ", msg, "\n"))
    if (!is.null(data) && is.list(data)) {
      last_item <- data[[length(data)]]
      if (!is.null(last_item)) {
        type <- if(!is.null(last_item$type)) last_item$type else "unknown"
        y0 <- if(!is.null(last_item$y0)) round(as.numeric(last_item$y0), 2) else if(type=="path") "三角形" else "N/A"
        x0 <- if(!is.null(last_item$x0)) substr(as.character(last_item$x0), 12, 19) else if(type=="path") "配置中" else "N/A"
        cat(paste0("   >> 種類: [", type, "] | 位置: ", y0, " | 時間: ", x0, "\n"))
        cat(paste0("   >> 合計データ数: ", length(data), " 件\n"))
      }
    }
  }

  load_data <- function(file_name) {
    tryCatch({
      req(file_name)
      df <- readRDS(file.path(DATA_DIR, file_name))
      d_col <- if("日付" %in% names(df)) "日付" else "d"
      t_col <- if("時間" %in% names(df)) "時間" else "t"
      df$DateTime <- as.POSIXct(paste(df[[d_col]], df[[t_col]]), format="%Y/%m/%d %H:%M", tz="Asia/Tokyo")
      if (all(is.na(df$DateTime))) df$DateTime <- as.POSIXct(paste(df[[d_col]], df[[t_col]]), format="%Y-%m-%d %H:%M:%S", tz="Asia/Tokyo")
      df$始値 <- as.numeric(gsub(",", "", as.character(df[[if("始値" %in% names(df)) "始値" else "o"]])))
      df$高値 <- as.numeric(gsub(",", "", as.character(df[[if("高値" %in% names(df)) "高値" else "h"]])))
      df$安値 <- as.numeric(gsub(",", "", as.character(df[[if("安値" %in% names(df)) "安値" else "l"]])))
      df$終値 <- as.numeric(gsub(",", "", as.character(df[[if("終値" %in% names(df)) "終値" else "c"]])))
      return(df[df$安値 > 0, ])
    }, error = function(e) { return(NULL) })
  }

  data_high <- reactive({ load_data(input$select_high) })
  data_low <- reactive({ load_data(input$select_low) })

  # --- 文字入力 (クリック位置に直接配置) ---
  observeEvent(input$tool_text_commit, {
    req(input$tool_text_commit)
    new_anno <- list(
      x = input$tool_text_commit$x,
      y = input$tool_text_commit$y,
      text = input$tool_text_commit$text, showarrow = FALSE, xref = "x", yref = "y",
      font = list(color = input$style_color, size = 14), captureevents = TRUE, editable = TRUE
    )
    updated <- c(stored_annotations(), list(new_anno))
    stored_annotations(updated)
    plotlyProxy("main_chart", session) %>% plotlyProxyInvoke("relayout", list(annotations = updated))
    log_info(paste0("文字「", input$tool_text_commit$text, "」を固定しました"))
  })

  # --- 波動解析・細分化回路 (価格データ変更時のみ計算) ---
  zigzag_shapes <- reactive({
    if (!input$opt_wave) return(list())
    df <- if (input$tf_active == "high") data_high() else data_low()
    if (is.null(df) || nrow(df) < 20) return(list())
    
    # R/wave_logic.R の高速解析エンジンを呼び出し
    # (内部で自動的にホルダーキャッシュが働きます)
    calculate_zigzag_shapes(df, threshold = 0.01)
  })

  # チャート反映の統合回路 (図形描画と波動解析を並行して合成)
  observe({
    user_s <- stored_shapes()
    zz_s   <- zigzag_shapes()
    
    # 図形データと波動解析データを合体させてチャートへ送る
    all_shapes <- c(user_s, zz_s)
    
    # [整合性] 自ら更新する際は次の同期を無視するフラグを立てる
    ignore_next_sync(TRUE)
    
    plotlyProxy("main_chart", session) %>% 
      plotlyProxyInvoke("relayout", list(shapes = all_shapes))
    
    # ログは点数が変わった時だけ出すように変更 (連打防止)
    if (length(zz_s) > 0) {
      current_pts <- length(zz_s) + 1
      if (!exists("prev_pts", envir = session$userData) || session$userData$prev_pts != current_pts) {
        log_info(paste0("ZigZag解析表示完了: ", current_pts, "点"))
        session$userData$prev_pts <- current_pts
      }
    }
  })

  # --- JSON同期門 (図形データの記録・保存を最優先し、解析とは分離) ---
  observeEvent(input$sync_shapes_json, {
    # [整合性] サーバー起因の更新による返信なら無視する
    if (ignore_next_sync()) {
      ignore_next_sync(FALSE)
      return()
    }
    
    req(input$sync_shapes_json)
    raw_shapes <- jsonlite::fromJSON(input$sync_shapes_json, simplifyVector = FALSE)
    raw_shapes <- force_list(raw_shapes)
    
    # [重要] 自動計算されたZigZagなどは保存対象から除外
    # これにより、ユーザーの描画データだけが「純粋な資産」として守られます
    shapes <- Filter(function(s) {
      is.null(s$is_zigzag) || !s$is_zigzag
    }, raw_shapes)
    
    # 座標の検証 (1970年へのジャンプを防止)
    shapes <- lapply(shapes, function(s) {
      if (!is.null(s$x0) && (is.null(s$x0) || s$x0 == 0 || s$x0 == "null")) return(NULL)
      s
    })
    shapes <- shapes[!sapply(shapes, is.null)]

    if (!identical(shapes, stored_shapes())) {
      undo_stack(c(list(list(shapes = stored_shapes(), annos = stored_annotations())), undo_stack()))
      stored_shapes(shapes)
      save_drawings(shapes, stored_annotations())
    }
  }, ignoreNULL = FALSE)



  # --- 文字入力・同期門 ---
  observeEvent(input$sync_annotations_json, {
    req(input$sync_annotations_json)
    annos <- jsonlite::fromJSON(input$sync_annotations_json, simplifyVector = FALSE)
    annos <- force_list(annos)
    
    if (!identical(annos, stored_annotations())) {
      stored_annotations(annos)
      save_drawings(stored_shapes(), annos)
    }
  }, ignoreNULL = FALSE)

  # ツール切り替え実況
  switch_tool <- function(tool) {
    active_tool(tool)
    log_info(paste0("ツールを [", tool, "] に切り替えました"))
    tools <- c("pan", "line", "hline", "vline", "rect", "circle", "tri", "text", "channel")
    for(t in tools) {
      if(t == tool) shinyjs::addClass(paste0("tool_", t), "active")
      else shinyjs::removeClass(paste0("tool_", t), "active")
    }
    session$sendCustomMessage("set_js_tool", tool)
    
    # [整合性] すべてのツールモードを網羅し、命令の欠落を解消
    target_mode <- switch(tool, 
      "line"   = "drawline", 
      "hline"  = "drawline", 
      "vline"  = "drawline", 
      "rect"   = "drawrect", 
      "circle" = "drawcircle", 
      "channel"= "drawline",
      "pan")
    
    plotlyProxy("main_chart", session) %>% 
      plotlyProxyInvoke("relayout", list(dragmode = target_mode, 
                                         newshape = list(line = list(color=input$style_color, width=as.numeric(input$style_width)))))
    
    if(tool == "tri") {
      # 三角形時は明示的にJSメッセージを送り、モードをpanに固定する
      session$sendCustomMessage("js_add_triangle", list(color = input$style_color, width = as.numeric(input$style_width)))
    }
  }

  lapply(c("pan", "line", "hline", "vline", "rect", "circle", "tri", "text", "channel"), function(t) {
    observeEvent(input[[paste0("tool_", t)]], { switch_tool(t) })
  })

  output$main_chart <- renderPlotly({
    df_m <- if (input$tf_active == "high") data_high() else data_low()
    req(df_m)
    
    # MT4スタイル: 解像度を高め、ヒゲを最細にし、Bodyの塗りつぶしを廃止
    plot_ly(df_m, x = ~DateTime, type = "candlestick",
            open = ~始値, high = ~高値, low = ~安値, close = ~終値,
            increasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)"),
            decreasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)")) %>%
      layout(dragmode = "pan",
             paper_bgcolor = "white", plot_bgcolor = "white",
             shapes = isolate(stored_shapes()),
             annotations = isolate(stored_annotations()),
             yaxis = list(title = "価格", type = "log", autorange = TRUE),
             xaxis = list(title = "時間", rangeslider = list(visible = FALSE))) %>%
      config(editable = TRUE, scrollZoom = TRUE, displayModeBar = FALSE,
             edits = list(shapePosition = TRUE, annotationPosition = TRUE, annotationText = TRUE)) %>%
      onRender("function(el, x) { apply_interaction_logic(el); }")
  })

  
  observeEvent(input$btn_undo, {
    req(length(undo_stack()) > 0)
    log_info("戻る(Undo)を実行しました")
    current <- list(shapes = stored_shapes(), annos = stored_annotations())
    redo_stack(c(list(current), redo_stack()))
    prev <- undo_stack()[[1]]; undo_stack(undo_stack()[-1])
    stored_shapes(prev$shapes); stored_annotations(prev$annos)
    plotlyProxy("main_chart", session) %>% plotlyProxyInvoke("relayout", list(shapes = prev$shapes, annotations = prev$annos))
  })

  # Step C: 進む(Redo)門 (診断不合格箇所の修復)
  observeEvent(input$btn_redo, {
    req(length(redo_stack()) > 0)
    log_info("進む(Redo)を実行しました")
    current <- list(shapes = stored_shapes(), annos = stored_annotations())
    undo_stack(c(list(current), undo_stack()))
    next_data <- redo_stack()[[1]]; redo_stack(redo_stack()[-1])
    stored_shapes(next_data$shapes); stored_annotations(next_data$annos)
    plotlyProxy("main_chart", session) %>% plotlyProxyInvoke("relayout", list(shapes = next_data$shapes, annotations = next_data$annos))
  })

  output$status_msg <- renderUI({
    tool_txt <- switch(active_tool(), "pan"="移動", "line"="トレンド線", "hline"="水平線", "vline"="垂直線", "rect"="矩形", "circle"="円", "tri"="三角形", "text"="文字", "channel"="平行線")
    tagList(span(style="font-weight:bold; color:#007bff;", paste0("状況：【", tool_txt, "モード】")), span(" 準備完了"))
  })

  observeEvent(input$btn_clear, { 
    log_info("全消去を実行しました")
    stored_shapes(list()); stored_annotations(list())
    plotlyProxy("main_chart", session) %>% plotlyProxyInvoke("relayout", list(shapes = list(), annotations = list()))
  })
}
