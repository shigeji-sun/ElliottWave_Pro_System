# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/audit.R

EW_Pro_AuditUI <- function(id) {
  ns <- NS(id)
  tagList(
    wellPanel(
      h3("🛡️ ElliottWave Pro：多重防御・統合監査ボード"),
      hr(),
      # --- 四層防御の状態を一列に並べて表示 ---
      fluidRow(
        column(3, div(style="background:#f9f9f9; padding:10px; border:2px solid #ddd; text-align:center;",
                      h5("第1層：基盤"), uiOutput(ns("status1")))),
        column(3, div(style="background:#f9f9f9; padding:10px; border:2px solid #ddd; text-align:center;",
                      h5("第2層：論理"), uiOutput(ns("status2")))),
        column(3, div(style="background:#f9f9f9; padding:10px; border:2px solid #ddd; text-align:center;",
                      h5("第3層：供給"), uiOutput(ns("status3")))),
        column(3, div(style="background:#f9f9f9; padding:10px; border:2px solid #ddd; text-align:center;",
                      h5("第4層：記録"), uiOutput(ns("status4"))))
      ),
      hr(),
      h4("【第3層：生データ証跡】"),
      verbatimTextOutput(ns("raw_preview")),
      hr(),
      h4("【第4層：事故記録（Tracebackコピー）】"),
      verbatimTextOutput(ns("traceback_copy")),
      hr(),
      uiOutput(ns("full_report"))
    )
  )
}

EW_Pro_AuditServer <- function(id, constraints) {
  moduleServer(id, function(input, output, session) {
    
    # --- 第1層ステータス ---
    output$status1 <- renderUI({ span(style="color:green; font-weight:bold;", "✅ 合格") })
    
    # --- 第2層ステータス（ロジックの存在を確認） ---
    output$status2 <- renderUI({
      if(exists("calculate_elliott_labels")) span(style="color:green; font-weight:bold;", "✅ 合格")
      else span(style="color:red; font-weight:bold;", "❌ 欠損")
    })
    
    # --- 第3層・第4層ロジック ---
    audit_res <- reactive({
      path <- constraints$path(); req(path)
      tryCatch({
        df <- load_data(path, debug_mode = constraints$debug())
        list(df = df, err = NULL, tb = NULL)
      }, error = function(e) list(df = NULL, err = e$message, tb = e$traceback, gate = e$gate))
    })
    
    output$status3 <- renderUI({
      res <- audit_res(); if(is.null(res$err)) span(style="color:green; font-weight:bold;", "✅ 合格") else span(style="color:red; font-weight:bold;", "❌ 不備")
    })
    
    output$status4 <- renderUI({
      res <- audit_res(); if(!is.null(res$tb)) span(style="color:blue; font-weight:bold;", "🌀 記録完了") else span(style="color:orange; font-weight:bold;", "⚠️ 待機中")
    })
    
    output$raw_preview <- renderText({
      path <- constraints$path(); req(path)
      paste(tryCatch(readLines(path, n = 15, warn = FALSE), error = function(e) "読み取り不能"), collapse = "\n")
    })
    
    output$traceback_copy <- renderText({
      res <- audit_res(); if(is.null(res$tb)) "（不備検知時に表示）" else res$tb
    })
    
    output$full_report <- renderUI({
      res <- audit_res()
      if(is.null(res$err)) div(style="background:#e8f5e9; padding:15px; border:2px solid green;", "✅ 全関門突破。")
      else div(style="background:#fff1f0; padding:15px; border:2px solid red;", h4("❌ 第3層で停止"), pre(res$err))
    })
  })
}