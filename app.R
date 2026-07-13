#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
library(shiny)
library(plotly)
library(ggplot2)
library(dplyr)
library(lubridate)

# ==============================================================================
# ♯ [ブロック1] 依存関係と固定絶対パスの定義
# ==============================================================================
# 💡 getwd()による階層のネジレを物理的に完全遮断するため、エクスプローラーの実態パスを固定します。
DATA_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/tests/test-data"

# ==============================================================================
# ♯ [ブロック2] 純粋RDS単一ロード ＆ 時間表示単位完全統一処理エンジン
# ==============================================================================
# CSV操作、グローバル変数の汚染、および文字数決め打ちの切り出しを完全に排除。
# どんなにバラバラな時間表示の単位であっても、上流で「HH:MM:SS」へ強制統一するロジックです。
process_strict_data <- function(time_frame, start_date, end_date) {
  
  # 指定された時間足の「.csv.rds」ファイルパスのみを厳格に合成
  rds_file <- file.path(DATA_DIR, paste0(time_frame, ".csv.rds"))
  
  if (!file.exists(rds_file)) {
    return(list(data = NULL, stats = list(path = "未検出", count = 0, locf = 0)))
  }
  
  # RDSファイルからダイレクトにデータをメモリへロード
  df <- tryCatch({ base::readRDS(rds_file) }, error = function(e) NULL)
  
  if (is.null(df) || nrow(df) == 0) {
    return(list(data = NULL, stats = list(path = "読込失敗または空", count = 0, locf = 0)))
  }
  
  # 列名の標準化（非ASCII日本語文字の完全翻訳マッピング。%in= などのタイポは完全排除済）
  actual_cols <- colnames(df)
  if ("日付" %in% actual_cols) colnames(df)[colnames(df) == "日付"] <- "DATE"
  if ("時間" %in% actual_cols) colnames(df)[colnames(df) == "時間"] <- "TIME"
  if ("始値" %in% actual_cols) colnames(df)[colnames(df) == "始値"] <- "OPEN"
  if ("高値" %in% actual_cols) colnames(df)[colnames(df) == "高値"] <- "HIGH"
  if ("安値" %in% actual_cols) colnames(df)[colnames(df) == "安値"] <- "LOW"
  if ("終値" %in% actual_cols) colnames(df)[colnames(df) == "終値"] <- "CLOSE"
  colnames(df) <- toupper(colnames(df))
  
  if (!"DATE" %in% colnames(df)) {
    return(list(data = NULL, stats = list(path = "DATE列欠損エラー", count = 0, locf = 0)))
  }
  
  # 日付型の先頭10文字厳格フォーマット化
  df$DATE <- as.Date(substr(as.character(df$DATE), 1, 10))
  
  # ── 🌟【時間表示の単位を完全にそろえる厳格クレンジング】 ──
  # 画像にあった「1899-12-30」のゴミを分解し、秒の有無（09:00 と 09:00:00）を「HH:MM:SS」へ強制統一します。
  if ("TIME" %in% colnames(df)) {
    df$CLEAN_TIME <- tryCatch({
      # 文字列から日付部分を切り離し、時刻部分のみを抽出して解析
      time_part <- sapply(strsplit(as.character(df$TIME), " "), tail, 1)
      parsed_time <- lubridate::hms(time_part)
      
      # 全てのレコードを「2桁固定の 時:分:秒」という同一の表現単位へ完全シリアライズ
      sprintf("%02d:%02d:%02d", 
              parsed_time@hour, 
              parsed_time@minute, 
              parsed_time@second)
    }, error = function(e) {
      # 万が一のエラー時は、安全弁としてPOSIXctフォーマットを適用
      format(as.POSIXct(df$TIME, tz = "UTC", optional = TRUE), "%H:%M:%S")
    })
    
    # 異常値（NA文字など）が混入した場合の最終セーフティ
    if (any(is.na(df$CLEAN_TIME)) || any(df$CLEAN_TIME == "NA:NA:NA")) {
      df$CLEAN_TIME <- format(as.POSIXct(df$TIME, tz = "UTC", optional = TRUE), "%H:%M:%S")
    }
  }
  
  # ── 🌟【最優先リペア】単位が完全にそろった時刻をベースに、最上流ステージで昇順ソート ──
  # 重複データ（distinct）も文字のブレがなくなったため、ここで1行の漏れもなく確実に一元化されます。
  if ("TIME" %in% colnames(df) && "CLEAN_TIME" %in% colnames(df)) {
    df <- df %>% dplyr::arrange(DATE, CLEAN_TIME) %>% dplyr::distinct(DATE, CLEAN_TIME, .keep_all = TRUE)
  } else {
    df <- df %>% dplyr::arrange(DATE) %>% dplyr::distinct(DATE, .keep_all = TRUE)
  }
  
  # 指定期間での確実なフィルタリング
  df_filtered <- df %>% dplyr::filter(DATE >= as.Date(start_date) & DATE <= as.Date(end_date))
  total_rows <- nrow(df_filtered)
  
  if (total_rows == 0) {
    return(list(data = NULL, stats = list(path = "該当期間データなし", count = 0, locf = 0)))
  }
  
  # 完全に並び替えられた時系列ラインに対してLOCF補完を執行（タイムトラベル現象の完全防御）
  is_missing <- function(val) { is.na(val) || val == "" || is.nan(val) }
  locf_count <- 0
  
  if (total_rows > 1) {
    for (i in 2:total_rows) {
      if (is_missing(df_filtered$OPEN[i]) || is_missing(df_filtered$HIGH[i]) || is_missing(df_filtered$LOW[i]) || is_missing(df_filtered$CLOSE[i])) {
        df_filtered$OPEN[i]  <- df_filtered$CLOSE[i-1]
        df_filtered$HIGH[i]  <- df_filtered$CLOSE[i-1]
        df_filtered$LOW[i]   <- df_filtered$CLOSE[i-1]
        df_filtered$CLOSE[i] <- df_filtered$CLOSE[i-1]
        locf_count  <- locf_count + 1
      }
    }
  }
  
  # X軸カテゴリ軸の合成（単位がそろった美しい文字列「日付 時刻」）
  if ("CLEAN_TIME" %in% colnames(df_filtered)) {
    df_filtered$CHART_X <- paste(df_filtered$DATE, df_filtered$CLEAN_TIME)
  } else {
    df_filtered$CHART_X <- as.character(df_filtered$DATE)
  }
  
  return(list(
    data = df_filtered,
    stats = list(path = rds_file, count = total_rows, locf = locf_count)
  ))
}

# ==============================================================================
# ♯ [ブロック3] UI 側 (7つの時間足を完全に解放・単一データ連動設計)
# ==============================================================================
ui <- fluidPage(
  titlePanel("Elliottwave Pro v9.02 [Strict Unit-Sync System]"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      div(style = "background-color: #fcfcfc; padding: 10px;",
          actionButton("home_btn", "🏠 HOME", class = "btn-info", style = "color: white; font-weight: bold;"),
          actionButton("back_btn", "↩ 戻す", class = "btn-warning", style = "color: white; font-weight: bold;"),
          hr(),
          radioButtons("mode_select", "作図/モード", choices = c("移動", "トレンド", "文字", "削除"), inline = TRUE),
          
          fluidRow(
            column(6, selectInput(inputId = "color_select", label = "色", choices = c("橙", "青", "赤"))),
            column(6, selectInput(inputId = "width_select", label = "太さ", choices = c(1, 2, 3)))
          ),
          
          textInput("text_stamp", "文字スタンプ", value = "1"),
          checkboxInput("is_bold", "太字(B)", value = FALSE),
          hr(),
          sliderInput("sensitivity_a", "感度A %", min = 0.1, max = 10, value = 3, step = 0.1),
          sliderInput("sensitivity_b", "感度B %", min = 0.1, max = 10, value = 1, step = 0.1),
          actionButton("run_analysis", "🚀 解析実行", class = "btn-primary", style = "width: 100%; font-weight: bold; font-size: 15px;"),
          hr(),
          
          # メイン・サブともに1min〜60minのすべてのRDSを完全に自由選定化
          selectInput("main_y1", "メイン (Y1) 時間足:", 
                      choices = c("1min", "3min", "5min", "10min", "20min", "30min", "60min"), 
                      selected = "60min"),
          
          selectInput("sub_y2", "重ね書き (Y2) 時間足:", 
                      choices = c("1min", "3min", "5min", "10min", "20min", "30min", "60min"), 
                      selected = "1min"),
          
          dateRangeInput("chart_date_range", "表示期間選定 (Date Range):",
                         start = "2021-01-01", end = "2026-07-07",
                         separator = " ～ ", format = "yyyy-mm-dd")
      )
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        tabPanel("📈 チャート解析", br(), plotlyOutput("candle_plot", height = "550px")),
        tabPanel("🛡 構造データ監査ボード", br(), h4("📊 RDSデータ処理 整合性統計（事実数値）", style = "font-weight: bold;"), tableOutput("audit_table"))
      )
    )
  )
)

# ==============================================================================
# ♯ [ブロック4] Server 側 (データ連動・リアクティブ一元化)
# ==============================================================================
server <- function(input, output, session) {
  
  # メイン時間足の純粋RDS処理（リアクティブ制御により選択値変更を即時検知）
  main_resolved <- reactive({
    process_strict_data(input$main_y1, input$chart_date_range[1], input$chart_date_range[2])
  })
  
  # 重ね書きサブ時間足の純粋RDS処理
  sub_resolved <- reactive({
    process_strict_data(input$sub_y2, input$chart_date_range[1], input$chart_date_range[2])
  })
  
  # 📈 ローソク足チャート描画
  output$candle_plot <- plotly::renderPlotly({
    res <- main_resolved()
    df  <- res$data
    
    if (is.null(df) || nrow(df) == 0) {
      return(plotly::plot_ly() %>% plotly::layout(title = "指定された時間足RDSデータの取得、または時系列ソートに失敗しました。"))
    }
    
    strict_black_style <- list(color = "black", width = 1)
    
    plotly::plot_ly(data = df, x = ~CHART_X, type = "candlestick",
                    open = ~OPEN, high = ~HIGH, low = ~LOW, close = ~CLOSE,
                    increasing = list(line = strict_black_style, fillcolor = "rgba(0,0,0,0)"),
                    decreasing = list(line = strict_black_style, fillcolor = "rgba(0,0,0,0)")) %>%
      plotly::layout(
        title = paste("時間単位完全統一済ローソク足チャート:", input$main_y1),
        xaxis = list(type = "category", title = "日時（単位統一・重複排除・昇順ソート確定）", rangeslider = list(visible = FALSE)),
        yaxis = list(title = "価格")
      )
  })
  
  # 🛡️ 実際の処理結果・統計情報を嘘偽りなく表（テーブル）形式で厳格に出力
  output$audit_table <- renderTable({
    m_stats <- main_resolved()$stats
    s_stats <- sub_resolved()$stats
    
    data.frame(
      項目 = c("選択された時間足", "物理アクセス対象（RDS）", "期間内総行数", "LOCF補完執行数"),
      メイン_Y1 = c(input$main_y1, m_stats$path, m_stats$count, m_stats$locf),
      サブ_Y2 = c(input$sub_y2, s_stats$path, s_stats$count, s_stats$locf),
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "m")
}

# ── アプリケーションの最終物理起動 ──
shinyApp(ui = ui, server = server)

library(shiny)
library(plotly)
library(ggplot2)
library(dplyr)
library(lubridate)

# ==============================================================================
# ♯ [ブロック1] 依存関係と固定絶対パスの定義
# ==============================================================================
# 💡 getwd()による階層のネジレを物理的に完全遮断するため、エクスプローラーの実態パスを固定します。
DATA_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/tests/test-data"

# ==============================================================================
# ♯ [ブロック2] 純粋RDS単一ロード ＆ 時間表示単位完全統一処理エンジン
# ==============================================================================
# CSV操作、グローバル変数の汚染、および文字数決め打ちの切り出しを完全に排除。
# どんなにバラバラな時間表示の単位であっても、上流で「HH:MM:SS」へ強制統一するロジックです。
process_strict_data <- function(time_frame, start_date, end_date) {
  
  # 指定された時間足の「.csv.rds」ファイルパスのみを厳格に合成
  rds_file <- file.path(DATA_DIR, paste0(time_frame, ".csv.rds"))
  
  if (!file.exists(rds_file)) {
    return(list(data = NULL, stats = list(path = "未検出", count = 0, locf = 0)))
  }
  
  # RDSファイルからダイレクトにデータをメモリへロード
  df <- tryCatch({ base::readRDS(rds_file) }, error = function(e) NULL)
  
  if (is.null(df) || nrow(df) == 0) {
    return(list(data = NULL, stats = list(path = "読込失敗または空", count = 0, locf = 0)))
  }
  
  # 列名の標準化（非ASCII日本語文字の完全翻訳マッピング。%in= などのタイポは完全排除済）
  actual_cols <- colnames(df)
  if ("日付" %in% actual_cols) colnames(df)[colnames(df) == "日付"] <- "DATE"
  if ("時間" %in% actual_cols) colnames(df)[colnames(df) == "時間"] <- "TIME"
  if ("始値" %in% actual_cols) colnames(df)[colnames(df) == "始値"] <- "OPEN"
  if ("高値" %in% actual_cols) colnames(df)[colnames(df) == "高値"] <- "HIGH"
  if ("安値" %in% actual_cols) colnames(df)[colnames(df) == "安値"] <- "LOW"
  if ("終値" %in% actual_cols) colnames(df)[colnames(df) == "終値"] <- "CLOSE"
  colnames(df) <- toupper(colnames(df))
  
  if (!"DATE" %in% colnames(df)) {
    return(list(data = NULL, stats = list(path = "DATE列欠損エラー", count = 0, locf = 0)))
  }
  
  # 日付型の先頭10文字厳格フォーマット化
  df$DATE <- as.Date(substr(as.character(df$DATE), 1, 10))
  
  # ── 🌟【時間表示の単位を完全にそろえる厳格クレンジング】 ──
  # 画像にあった「1899-12-30」のゴミを分解し、秒の有無（09:00 と 09:00:00）を「HH:MM:SS」へ強制統一します。
  if ("TIME" %in% colnames(df)) {
    df$CLEAN_TIME <- tryCatch({
      # 文字列から日付部分を切り離し、時刻部分のみを抽出して解析
      time_part <- sapply(strsplit(as.character(df$TIME), " "), tail, 1)
      parsed_time <- lubridate::hms(time_part)
      
      # 全てのレコードを「2桁固定の 時:分:秒」という同一の表現単位へ完全シリアライズ
      sprintf("%02d:%02d:%02d", 
              parsed_time@hour, 
              parsed_time@minute, 
              parsed_time@second)
    }, error = function(e) {
      # 万が一のエラー時は、安全弁としてPOSIXctフォーマットを適用
      format(as.POSIXct(df$TIME, tz = "UTC", optional = TRUE), "%H:%M:%S")
    })
    
    # 異常値（NA文字など）が混入した場合の最終セーフティ
    if (any(is.na(df$CLEAN_TIME)) || any(df$CLEAN_TIME == "NA:NA:NA")) {
      df$CLEAN_TIME <- format(as.POSIXct(df$TIME, tz = "UTC", optional = TRUE), "%H:%M:%S")
    }
  }
  
  # ── 🌟【最優先リペア】単位が完全にそろった時刻をベースに、最上流ステージで昇順ソート ──
  # 重複データ（distinct）も文字のブレがなくなったため、ここで1行の漏れもなく確実に一元化されます。
  if ("TIME" %in% colnames(df) && "CLEAN_TIME" %in% colnames(df)) {
    df <- df %>% dplyr::arrange(DATE, CLEAN_TIME) %>% dplyr::distinct(DATE, CLEAN_TIME, .keep_all = TRUE)
  } else {
    df <- df %>% dplyr::arrange(DATE) %>% dplyr::distinct(DATE, .keep_all = TRUE)
  }
  
  # 指定期間での確実なフィルタリング
  df_filtered <- df %>% dplyr::filter(DATE >= as.Date(start_date) & DATE <= as.Date(end_date))
  total_rows <- nrow(df_filtered)
  
  if (total_rows == 0) {
    return(list(data = NULL, stats = list(path = "該当期間データなし", count = 0, locf = 0)))
  }
  
  # 完全に並び替えられた時系列ラインに対してLOCF補完を執行（タイムトラベル現象の完全防御）
  is_missing <- function(val) { is.na(val) || val == "" || is.nan(val) }
  locf_count <- 0
  
  if (total_rows > 1) {
    for (i in 2:total_rows) {
      if (is_missing(df_filtered$OPEN[i]) || is_missing(df_filtered$HIGH[i]) || is_missing(df_filtered$LOW[i]) || is_missing(df_filtered$CLOSE[i])) {
        df_filtered$OPEN[i]  <- df_filtered$CLOSE[i-1]
        df_filtered$HIGH[i]  <- df_filtered$CLOSE[i-1]
        df_filtered$LOW[i]   <- df_filtered$CLOSE[i-1]
        df_filtered$CLOSE[i] <- df_filtered$CLOSE[i-1]
        locf_count  <- locf_count + 1
      }
    }
  }
  
  # X軸カテゴリ軸の合成（単位がそろった美しい文字列「日付 時刻」）
  if ("CLEAN_TIME" %in% colnames(df_filtered)) {
    df_filtered$CHART_X <- paste(df_filtered$DATE, df_filtered$CLEAN_TIME)
  } else {
    df_filtered$CHART_X <- as.character(df_filtered$DATE)
  }
  
  return(list(
    data = df_filtered,
    stats = list(path = rds_file, count = total_rows, locf = locf_count)
  ))
}

# ==============================================================================
# ♯ [ブロック3] UI 側 (7つの時間足を完全に解放・単一データ連動設計)
# ==============================================================================
ui <- fluidPage(
  titlePanel("Elliottwave Pro v9.02 [Strict Unit-Sync System]"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      div(style = "background-color: #fcfcfc; padding: 10px;",
          actionButton("home_btn", "🏠 HOME", class = "btn-info", style = "color: white; font-weight: bold;"),
          actionButton("back_btn", "↩ 戻す", class = "btn-warning", style = "color: white; font-weight: bold;"),
          hr(),
          radioButtons("mode_select", "作図/モード", choices = c("移動", "トレンド", "文字", "削除"), inline = TRUE),
          
          fluidRow(
            column(6, selectInput(inputId = "color_select", label = "色", choices = c("橙", "青", "赤"))),
            column(6, selectInput(inputId = "width_select", label = "太さ", choices = c(1, 2, 3)))
          ),
          
          textInput("text_stamp", "文字スタンプ", value = "1"),
          checkboxInput("is_bold", "太字(B)", value = FALSE),
          hr(),
          sliderInput("sensitivity_a", "感度A %", min = 0.1, max = 10, value = 3, step = 0.1),
          sliderInput("sensitivity_b", "感度B %", min = 0.1, max = 10, value = 1, step = 0.1),
          actionButton("run_analysis", "🚀 解析実行", class = "btn-primary", style = "width: 100%; font-weight: bold; font-size: 15px;"),
          hr(),
          
          # メイン・サブともに1min〜60minのすべてのRDSを完全に自由選定化
          selectInput("main_y1", "メイン (Y1) 時間足:", 
                      choices = c("1min", "3min", "5min", "10min", "20min", "30min", "60min"), 
                      selected = "60min"),
          
          selectInput("sub_y2", "重ね書き (Y2) 時間足:", 
                      choices = c("1min", "3min", "5min", "10min", "20min", "30min", "60min"), 
                      selected = "1min"),
          
          dateRangeInput("chart_date_range", "表示期間選定 (Date Range):",
                         start = "2021-01-01", end = "2026-07-07",
                         separator = " ～ ", format = "yyyy-mm-dd")
      )
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        tabPanel("📈 チャート解析", br(), plotlyOutput("candle_plot", height = "550px")),
        tabPanel("🛡 構造データ監査ボード", br(), h4("📊 RDSデータ処理 整合性統計（事実数値）", style = "font-weight: bold;"), tableOutput("audit_table"))
      )
    )
  )
)

# ==============================================================================
# ♯ [ブロック4] Server 側 (データ連動・リアクティブ一元化)
# ==============================================================================
server <- function(input, output, session) {
  
  # メイン時間足の純粋RDS処理（リアクティブ制御により選択値変更を即時検知）
  main_resolved <- reactive({
    process_strict_data(input$main_y1, input$chart_date_range[1], input$chart_date_range[2])
  })
  
  # 重ね書きサブ時間足の純粋RDS処理
  sub_resolved <- reactive({
    process_strict_data(input$sub_y2, input$chart_date_range[1], input$chart_date_range[2])
  })
  
  # 📈 ローソク足チャート描画
  output$candle_plot <- plotly::renderPlotly({
    res <- main_resolved()
    df  <- res$data
    
    if (is.null(df) || nrow(df) == 0) {
      return(plotly::plot_ly() %>% plotly::layout(title = "指定された時間足RDSデータの取得、または時系列ソートに失敗しました。"))
    }
    
    strict_black_style <- list(color = "black", width = 1)
    
    plotly::plot_ly(data = df, x = ~CHART_X, type = "candlestick",
                    open = ~OPEN, high = ~HIGH, low = ~LOW, close = ~CLOSE,
                    increasing = list(line = strict_black_style, fillcolor = "rgba(0,0,0,0)"),
                    decreasing = list(line = strict_black_style, fillcolor = "rgba(0,0,0,0)")) %>%
      plotly::layout(
        title = paste("時間単位完全統一済ローソク足チャート:", input$main_y1),
        xaxis = list(type = "category", title = "日時（単位統一・重複排除・昇順ソート確定）", rangeslider = list(visible = FALSE)),
        yaxis = list(title = "価格")
      )
  })
  
  # 🛡️ 実際の処理結果・統計情報を嘘偽りなく表（テーブル）形式で厳格に出力
  output$audit_table <- renderTable({
    m_stats <- main_resolved()$stats
    s_stats <- sub_resolved()$stats
    
    data.frame(
      項目 = c("選択された時間足", "物理アクセス対象（RDS）", "期間内総行数", "LOCF補完執行数"),
      メイン_Y1 = c(input$main_y1, m_stats$path, m_stats$count, m_stats$locf),
      サブ_Y2 = c(input$sub_y2, s_stats$path, s_stats$count, s_stats$locf),
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "m")
}

# ── アプリケーションの最終物理起動 ──
shinyApp(ui = ui, server = server)