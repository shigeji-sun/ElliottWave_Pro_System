# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/audit.R
library(shiny)

EW_Pro_AuditUI <- function(id) {
  ns <- NS(id)
  tagList(
    wellPanel(
      h3("🔵 誓約遵守：物理データ厳格監査"),
      div(style="background-color: #f8f9fa; padding: 15px; border-left: 5px solid #007bff; margin-bottom: 20px;",
          h5("【開示：時間軸の物理復元ロジック】"),
          tags$code("combined_text = paste(substr(d_raw, 1, 10), gsub('.*T|Z', '', t_raw))")),
      hr(),
      h4("【物理抽出プロセス（証跡）】"),
      tableOutput(ns("universal_table")),
      hr(),
      h4("【最終判定レポート】"),
      uiOutput(ns("status_report")) # 確実にここに表示
    )
  )
}

EW_Pro_AuditServer <- function(id, constraints) {
  moduleServer(id, function(input, output, session) {
    audit_results <- reactive({
      path <- constraints$path(); req(path)
      tryCatch({
        df <- load_data(path)
        list(df = df, error = NULL)
      }, error = function(e) {
        list(df = NULL, error = e$message) # load_dataで生成した詳細レポートを受け取る
      })
    })
    
    output$universal_table <- renderTable({
      res <- audit_results(); if (!is.null(res$error)) return(NULL)
      head(res$df[, c("d_raw", "t_raw", "combined_text", "datetime_posix")], 5)
    })
    
    output$status_report <- renderUI({
      res <- audit_results()
      if (is.null(res$error)) {
        div(style="background-color: #e8f5e9; padding: 15px; border: 2px solid #2e7d32; color: #1b5e20;",
            h4("✅ 物理的真実性を確認。合格。"))
      } else {
        div(style="background-color: #fff1f0; padding: 15px; border: 3px solid #f5222d; border-radius: 8px;",
            h4(style="color: #cf1322;", "❌ 【物理不備による解析強制停止：詳細報告】"),
            pre(res$error)) # 赤い箱の中に詳細を流し込む
      }
    })
  })
}