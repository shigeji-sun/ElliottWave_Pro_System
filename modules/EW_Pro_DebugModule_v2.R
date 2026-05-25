# modules/EW_Pro_DebugModule_v2.R (高信頼性・エラー自動回避版)
# ElliottWave Pro - システム稼働状況・最適化監査モジュール

library(shiny)
library(dplyr)

EW_Pro_DebugUI <- function(id) {
  ns <- NS(id)
  tagList(
    h4("🛠️ システム稼働・最適化監査レポート"),
    verbatimTextOutput(ns("system_stats")),
    tableOutput(ns("data_snapshot"))
  )
}

EW_Pro_DebugServer <- function(id, df_input) {
  moduleServer(id, function(input, output, session) {
    
    # データの取得ロジック (関数かどうかを自動判別して一貫性を確保)
    get_df <- reactive({
      if (is.function(df_input)) {
        df_input()
      } else {
        df_input
      }
    })
    
    # 稼働状況の概要 (最適化の証拠)
    output$system_stats <- renderText({
      df <- get_df()
      req(df)
      
      # 属性情報の抽出
      cache_hit <- attr(df, "cache_hit") %||% FALSE
      proc_time <- attr(df, "proc_time") %||% "N/A"
      
      paste0(
        "--- 監査結果 ---\n",
        "🚀 最適化ステータス: ", ifelse(cache_hit == TRUE, "✅ [CACHE HIT] 高速ロード完了", "⚠️ [CALCULATED] 新規計算実行"), "\n",
        "⏱️ 処理時間        : ", proc_time, " sec\n",
        "📈 総データ行数    : ", nrow(df), " rows\n",
        "📅 期間            : ", min(df$datetime), " ～ ", max(df$datetime), "\n",
        "-----------------"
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

# ユーティリティ: NULL時のデフォルト値
`%||%` <- function(a, b) if (!is.null(a)) a else b
