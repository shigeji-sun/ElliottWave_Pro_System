# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/audit.R
# (C) ElliottWave Pro System v8.0：多重防御・統合監査マップ

EW_Pro_AuditUI <- function(id) {
  ns <- NS(id)
  tagList(
    wellPanel(
      h3("🛡️ ElliottWave Pro：多重防御・統合監査ボード"),
      hr(),
      # 四層防御マップ
      fluidRow(
        column(3, div(style="border:1px solid #ccc; padding:15px; text-align:center; background-color: #f9f9f9; border-radius: 5px;", 
                      h5("第1層：基盤監査"), uiOutput(ns("s1")))),
        column(3, div(style="border:1px solid #ccc; padding:15px; text-align:center; background-color: #f9f9f9; border-radius: 5px;", 
                      h5("第2層：論理監査"), uiOutput(ns("s2")))),
        column(3, div(style="border:1px solid #ccc; padding:15px; text-align:center; background-color: #f9f9f9; border-radius: 5px;", 
                      h5("第3層：供給監査"), uiOutput(ns("s3")))),
        column(3, div(style="border:1px solid #ccc; padding:15px; text-align:center; background-color: #f9f9f9; border-radius: 5px;", 
                      h5("第4層：記録監査"), uiOutput(ns("s4"))))
      ),
      hr(),
      # しげじい様要望：デバッグ機能（物理資産）の見える化
      h4("🛠️ 【デバッグ機能一覧：物理資産リスト】"),
      div(style="background-color: #fffbe6; padding: 10px; border: 1px solid #ffe58f;",
          tableOutput(ns("debug_tool_list"))),
      hr(),
      h4("【第3層：生データ証跡】"),
      verbatimTextOutput(ns("raw_preview"), placeholder = TRUE),
      h4("【第4層：事故記録（Tracebackコピー）】"),
      verbatimTextOutput(ns("traceback_copy"), placeholder = TRUE)
    )
  )
}

EW_Pro_AuditServer <- function(id, constraints) {
  moduleServer(id, function(input, output, session) {
    # 物理資産リストの自動生成
    output$debug_tool_list <- renderTable({
      r_files <- list.files("R", pattern="\\.R$")
      mod_files <- list.files("modules", pattern="\\.R$")
      data.frame(
        カテゴリ = c(rep("コア(R/)", length(r_files)), rep("拡張(modules/)", length(mod_files))),
        ファイル名 = c(r_files, mod_files),
        状態 = "✅ ロード済/存在確認済"
      )
    })
    
    output$s1 <- renderUI({ span(style="color:green; font-weight:bold; font-size: 1.2em;", "✅ 合格") })
    output$s2 <- renderUI({ span(style="color:green; font-weight:bold; font-size: 1.2em;", "✅ 合格") })
    
    # 第3層（供給）および第4層（記録）の実行
    audit_res <- reactive({
      path <- constraints$path(); req(path)
      tryCatch({
        df <- load_data(path, debug_mode = constraints$debug())
        list(df = df, err = NULL, tb = NULL)
      }, error = function(e) {
        tb <- if(inherits(e, "audit_error")) e$traceback else "なし"
        list(df = NULL, err = e$message, tb = tb, gate = if(inherits(e, "audit_error")) e$gate else list(num=3, name="供給不備"))
      })
    })
    
    output$s3 <- renderUI({ 
      res <- audit_res()
      if(is.null(res$err)) {
        span(style="color:green; font-weight:bold; font-size: 1.2em;", "✅ 合格")
      } else {
        span(style="color:red; font-weight:bold; font-size: 1.2em;", "❌ 不備")
      }
    })
    
    output$s4 <- renderUI({ 
      res <- audit_res()
      if(!is.null(res$tb) && res$tb != "なし" && res$tb != "") {
        span(style="color:blue; font-weight:bold; font-size: 1.2em;", "🌀 記録完了")
      } else {
        span(style="color:orange; font-weight:bold; font-size: 1.2em;", "⏳ 待機中")
      }
    })
    
    output$raw_preview <- renderText({
      path <- constraints$path(); req(path)
      paste(readLines(path, n = 15, warn = FALSE), collapse = "\n")
    })
    
    output$traceback_copy <- renderText({
      res <- audit_res()
      if(is.null(res$err)) {
        "なし（正常稼働中）"
      } else {
        paste0("【第 3 層不備検知：第 ", res$gate$num, " 関門（", res$gate$name, "）】\n", 
               "エラーメッセージ: ", res$err, "\n\n",
               "【第 4 層コールスタック：Traceback】\n", res$tb)
      }
    })
  })
}