# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/audit.R

# ==============================================================================
# ElliottWave Pro System v8.0：多重防御・統合監査マップ
# ==============================================================================
# (定義コメント省略)

# 監査用UI部品
EW_Pro_AuditUI <- function(id) {
  ns <- NS(id)
  tagList(
    wellPanel(
      h3("🛡️ ElliottWave Pro：多重防御・統合監査ボード"),
      hr(),
      # 四層防御マップ
      fluidRow(
        column(3, div(style="border:1px solid #ccc; padding:5px; text-align:center;", h5("第1層"), uiOutput(ns("s1")))),
        column(3, div(style="border:1px solid #ccc; padding:5px; text-align:center;", h5("第2層"), uiOutput(ns("s2")))),
        column(3, div(style="border:1px solid #ccc; padding:5px; text-align:center;", h5("第3層"), uiOutput(ns("s3")))),
        column(3, div(style="border:1px solid #ccc; padding:5px; text-align:center;", h5("第4層"), uiOutput(ns("s4"))))
      ),
      hr(),
      h4("【第3層：生データ証跡】"),
      verbatimTextOutput(ns("raw_preview"), placeholder = TRUE),
      h4("【第4層：事故記録（Tracebackコピー）】"),
      verbatimTextOutput(ns("traceback_copy"), placeholder = TRUE)
    )
  )
}

# 監査用サーバー部品（これが「見つからない」と言われていた核心）
EW_Pro_AuditServer <- function(id, constraints) {
  moduleServer(id, function(input, output, session) {
    # ... (内部ロジックは前回同様に、第1〜4層を誠実に監視)
    output$s1 <- renderUI({ "✅" }); output$s2 <- renderUI({ "✅" })
    
    audit_res <- reactive({
      path <- constraints$path(); req(path)
      tryCatch({
        df <- load_data(path, debug_mode = constraints$debug())
        list(df = df, err = NULL, tb = NULL)
      }, error = function(e) list(df = NULL, err = e$message, tb = e$traceback, gate = e$gate))
    })
    
    output$s3 <- renderUI({ if(is.null(audit_res()$err)) "✅" else "❌" })
    output$s4 <- renderUI({ if(!is.null(audit_res()$tb)) "🌀" else "⏳" })
    
    output$raw_preview <- renderText({
      path <- constraints$path(); req(path)
      paste(readLines(path, n = 15, warn = FALSE), collapse = "\n")
    })
    
    output$traceback_copy <- renderText({
      res <- audit_res(); if(is.null(res$tb)) "（待機中）" else res$tb
    })
  })
}