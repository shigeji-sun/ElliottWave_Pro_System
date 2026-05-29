#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/modules/EW_Pro_DebugModule_v2.R
# modules/EW_Pro_DebugModule_v2.R (最終安定版 v3)
# ElliottWave Pro - システム稼働状況・最適化監査モジュール

library(shiny)
library(dplyr)

# ユーティリティ: NULL時のデフォルト値
`%||%` <- function(a, b) if (!is.null(a)) a else b

EW_Pro_DebugUI <- function(id) {
  ns <- NS(id)
  tagList(
    hr(),
    h4("🛠️ システム稼働・最適化監査レポート"),
    div(style = "background-color: #f8f9fa; padding: 15px; border-radius: 5px; border: 1px solid #ddd;",
        verbatimTextOutput(ns("system_stats")),
        h5("📊 データスナップショット (先頭10行)"),
        tableOutput(ns("data_snapshot"))
    )
  )
}

EW_Pro_DebugServer <- function(id, df_reactive) {
  moduleServer(id, function(input, output, session) {
    
    # データの取得 (Reactiveであることを前提に安全に呼び出し)
    get_df <- reactive({
      tryCatch({
        df <- df_reactive()
        return(df)
      }, error = function(e) { return(NULL) })
    })
    
    # 稼働状況の概要
    output$system_stats <- renderText({
      df <- get_df()
      if (is.null(df) || nrow(df) == 0) return("⌛ 解析実行待ち... (解析ボタンを押してください)")
      
      # 属性情報の抽出
      cache_hit <- attr(df, "cache_hit") %||% FALSE
      proc_time <- attr(df, "proc_time") %||% "N/A"
      
      paste0(
        "##################################################\n",
        "🚀 最適化ステータス: ", ifelse(cache_hit == TRUE, "✅ [CACHE HIT] 高速ロード完了", "⚠️ [CALCULATED] 新規計算実行"), "\n",
        "⏱️ 処理時間        : ", proc_time, " sec\n",
        "📈 総データ行数    : ", nrow(df), " rows\n",
        "📅 表示期間        : ", min(df$datetime), " ～ ", max(df$datetime), "\n",
        "##################################################"
      )
    })
    
    # データの中身
    output$data_snapshot <- renderTable({
      df <- get_df()
      req(df)
      head(df, 10)
    })
  })
}
