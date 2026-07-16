#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/inst/shiny/app.R
library(shiny)
library(plotly)
library(ggplot2)
library(dplyr)

# ==============================================================================
# ♯ [ブロック1] 物理絶対パスの厳格な一元定義（相対パス・getwd()の混在を完全禁止）
# ==============================================================================
# 💡 階層構造的な位置ずれを完全に防止するため、ファイル操作は常にこの絶対パスのみを経由させます。
DATA_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/tests/test-data"

# ==============================================================================
# ♯ [ブロック2] 絶対パス直撃・等間隔ロードエンジン（getwd()不使用）
# ==============================================================================
process_strict_data <- function(time_frame, start_date, end_date) {
  
  # 🌟【getwd()の完全廃止】
  # ファイルパスの決定、およびファイル存在確認（file.exists）において、動的検索やgetwd()を一切行わず、
  # 定義された絶対パス（DATA_DIR）からピンポイントで対象ファイルのみを直撃します。
  rds_file <- file.path(DATA_DIR, paste0(time_frame, ".csv.rds"))
  
  if (!file.exists(rds_file)) {
    return(list(data = NULL, stats = list(path = "未検出（絶対パスロック）", count = 0, locf = 0)))
  }
  
  df <- tryCatch({ base::readRDS(rds_file) }, error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0) return(list(data = NULL, stats = list(path = "読込失敗", count = 0, locf = 0)))
  
  # 列名標準化マッピング
  actual_cols <- colnames(df)
  if ("日付" %in% actual_cols) colnames(df)[colnames(df) == "日付"] <- "DATE"
  if ("時間" %in% actual_cols) colnames(df)[colnames(df) == "時間"] <- "TIME"
  if ("始値" %in% actual_cols) colnames(df)[colnames(df) == "始値"] <- "OPEN"
  if ("高値" %in% actual_cols) colnames(df)[colnames(df) == "高値"] <- "HIGH"
  if ("安値" %in% actual_cols) colnames(df)[colnames(df) == "安値"] <- "LOW"
  if ("終値" %in% actual_cols) colnames(df)[colnames(df) == "終値"] <- "CLOSE"
  colnames(df) <- toupper(colnames(df))
  
  if (!"DATE" %in% colnames(df)) return(list(data = NULL, stats = list(path = "DATE列欠損", count = 0, locf = 0)))
  
  # 日付・時刻のパース（お預かりした本物の60min足データの構造「T16:30:00Z」等に完全対応）
  df$DATE_CLEAN <- substr(as.character(df$DATE), 1, 10)
  
  if ("TIME" %in% colnames(df)) {
    df$TIME_CLEAN <- sapply(strsplit(as.character(df$TIME), "T"), function(x) {
      t_part <- if(length(x) > 1) x[2] else x[1]
      gsub("Z", "", t_part)
    })
    df$CHART_X <- paste(df$DATE_CLEAN, df$TIME_CLEAN)
  } else {
    df$CHART_X <- df$DATE_CLEAN
  }
  
  # 時系列順の物理ソートおよび重複排除（「日付 ＋ 時間」の全レコードを100%保持）
  df <- df %>% 
    dplyr::arrange(CHART_X) %>% 
    dplyr::distinct(CHART_X, .keep_all = TRUE)
  
  # 期間指定での厳格なフィルタリング
  df$COMPARE_DATE <- as.Date(df$DATE_CLEAN)
  df_filtered <- df %>% dplyr::filter(COMPARE_DATE >= as.Date(start_date) & COMPARE_DATE <= as.Date(end_date))
  total_rows <- nrow(df_filtered)
  
  if (total_rows == 0) return(list(data = NULL, stats = list(path = "該当期間データなし", count = 0, locf = 0)))
  
  # R言語規格準拠の等間隔LOCF補完執行エンジン（1行ずつ確実にループ処理）
  locf_count <- 0
  if (total_rows > 1) {
    for (i in 2:total_rows) {
      is_invalid_row <- is.na(df_filtered$OPEN[i]) || 
        is.na(df_filtered$HIGH[i]) || 
        is.na(df_filtered$LOW[i])  || 
        is.na(df_filtered$CLOSE[i])
      
      if (is_invalid_row) {
        df_filtered$OPEN[i]  <- df_filtered$CLOSE[i-1]
        df_filtered$HIGH[i]  <- df_filtered$CLOSE[i-1]
        df_filtered$LOW[i]   <- df_filtered$CLOSE[i-1]
        df_filtered$CLOSE[i] <- df_filtered$CLOSE[i-1]
        locf_count <- locf_count + 1
      }
    }
  }
  
  return(list(
    data = df_filtered,
    stats = list(path = rds_file, count = total_rows, locf = locf_count)
  ))
}

# ==============================================================================
# ♯ [ブロック3] UI 側 (絶対パス連動・一意のUI)
# ==============================================================================
ui <- fluidPage(
  titlePanel("Elliottwave Pro v9.93 [Absolute Path Lock System]"),
  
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
          
          selectInput("main_y1", "メイン (Y1) 時間足:", 
                      choices = c("1min", "3min", "5min", "10min", "20min", "30min", "60min"), 
                      selected = "60min"),
          
          selectInput("sub_y2", "重ね書き (Y2) 時間足:", 
                      choices = c("1min", "3min", "5min", "10min", "20min", "30min", "60min"), 
                      selected = "1min"),
          
          dateRangeInput("chart_date_range", "表示期間選定 (Date Range):",
                         start = "2021-01-01", end = "2021-01-15",
                         separator = " ～ ", format = "yyyy-mm-dd")
      )
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "main_tabs",
        tabPanel("📈 チャート解析", br(), plotlyOutput("candle_plot", height = "550px")),
        tabPanel("🛡 構造データ監査ボード", br(), h4("📊 RDSデータ全件抽出 整合性統計", style = "font-weight: bold;"), tableOutput("audit_table"))
      )
    )
  )
)

# ==============================================================================
# ♯ [ブロック4] Server 側 (単体黒・等間隔描画制御)
# ==============================================================================
server <- function(input, output, session) {
  
  main_resolved <- reactive({
    process_strict_data(input$main_y1, input$chart_date_range[1], input$chart_date_range[2])
  })
  
  sub_resolved <- reactive({
    process_strict_data(input$sub_y2, input$chart_date_range[1], input$chart_date_range[2])
  })
  
  output$candle_plot <- plotly::renderPlotly({
    res <- main_resolved()
    df  <- res$data
    
    if (is.null(df) || nrow(df) == 0) {
      return(plotly::plot_ly() %>% plotly::layout(title = "指定された時間足データの取得、または時系列ソートに失敗しました。"))
    }
    
    # 枠・ひげ・実体すべて単一の黒、中身は塗りつぶしなし（透明）
    strict_black_style <- list(color = "black", width = 1)
    
    plotly::plot_ly(data = df, x = ~CHART_X, type = "candlestick",
                    open = ~OPEN, high = ~HIGH, low = ~LOW, close = ~CLOSE,
                    increasing = list(line = strict_black_style, fillcolor = "rgba(0,0,0,0)"),
                    decreasing = list(line = strict_black_style, fillcolor = "rgba(0,0,0,0)")) %>%
      plotly::layout(
        title = paste("指定時間足データ 100%等間隔・全件プロット:", input$main_y1),
        xaxis = list(
          type = "category", 
          title = "日時スタンプ（1本ごとの等間隔連続配置）", 
          rangeslider = list(visible = FALSE),
          tickmode = "array",
          tickvals = ~CHART_X,
          nticks = min(nrow(df), 30),
          categoryorder = "array",
          categoryarray = ~CHART_X
        ),
        yaxis = list(title = "価格")
      )
  })
  
  output$audit_table <- renderTable({
    m_stats <- main_resolved()$stats
    s_stats <- sub_resolved()$stats
    
    data.frame(
      項目 = c("選択された時間足", "物理アクセス対象（RDS）", "期間内総総行数（描画された実際の足の数）", "LOCF補完執行数"),
      メイン_Y1 = c(input$main_y1, m_stats$path, m_stats$count, m_stats$locf),
      サブ_Y2 = c(input$sub_y2, s_stats$path, s_stats$count, s_stats$locf),
      stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE, bordered = TRUE, spacing = "m")
}
source("ui.R", local = TRUE)
source("server.R", local = TRUE)

shinyApp(ui = ui, server = server)