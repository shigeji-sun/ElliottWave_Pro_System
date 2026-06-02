# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/audit.R
# ==============================================================================
# ElliottWave Pro: 真実の診断エンジン (実測データ報告版)
# ==============================================================================

run_console_visual_audit <- function() {
  cat("\n##################################################\n")
  cat("🚀 【ElliottWave Pro】 物理監査レポート (", format(Sys.time(), "%H:%M:%S"), ")\n")
  cat("##################################################\n\n")
  
  cat("【手順 1/5】 💻 物理環境確認...\n")
  r_prof <- file.path(R.home("etc"), "Rprofile.site")
  cat("  📁 Rprofile実在性:", if(file.exists(r_prof)) "✅ 検出" else "❌ 未検出", "\n")
  
  cat("\n【手順 2/5】 🛠️  ライブラリ実働...\n")
  for(p in c("shiny", "plotly", "future", "TTR")) {
    cat("  💎", p, ":", if(requireNamespace(p, quietly=T)) paste0("v", packageVersion(p)) else "❌", "\n")
  }
  
  cat("\n【手順 3/5】 🔍 コード整合性チェック (app.R)...\n")
  if(file.exists("app.R")) {
    app_c <- readLines("app.R", warn=FALSE)
    cat("  🕵️ source='A' 登録:", any(grepl("source = \"A\"", app_c)), "\n")
    cat("  🕵️ markers+text 修正:", any(grepl("mode = \"markers\\+text\"", app_c)), "\n")
  }
  
  cat("\n【手順 4/5】 ❤️  並列エンジン実測...\n")
  cat("  ⚡ 実測コア数:", future::nbrOfWorkers(), "\n")
  
  cat("\n【手順 5/5】 🌲 ディレクトリ生表示...\n")
  print(list.files(".", recursive=FALSE))
  cat("\n>>> 診断完了。上記は全て現在のシステムの実測値です。\n\n")
}

EW_Pro_AuditUI <- function(id) {
  ns <- NS(id)
  tagList(
    h3("🛡️ リアル・システム診断（実測データ）"),
    uiOutput(ns("audit_status_box")),
    wellPanel(verbatimTextOutput(ns("audit_log_detailed"))),
    DT::DTOutput(ns("data_preview"))
  )
}

EW_Pro_AuditServer <- function(id, constraints) {
  moduleServer(id, function(input, output, session) {
    audit_data <- reactive({
      path <- constraints$path()
      if (is.null(path) || path == "") return(NULL)
      df <- tryCatch(load_data(path), error = function(e) NULL)
      vol <- if(!is.null(df)) max(df$High) - min(df$Low) else 0
      list(df = df, vol = vol, path = path, n_w = future::nbrOfWorkers())
    })
    
    output$audit_status_box <- renderUI({
      res <- audit_data(); if(is.null(res)) return(wellPanel("待機中..."))
      color <- if(res$vol > 0) "#d4edda" else "#f8d7da"
      wellPanel(style = paste0("background-color:", color), 
                tags$b(if(res$vol > 0) "✅ 正常変動を検知" else "⚠️ 改善見られず（変動なし）"))
    })
    
    output$audit_log_detailed <- renderText({
      res <- audit_data(); if(is.null(res)) return("解析対象を選択してください。")
      paste0("診断対象: ", res$path, "\n実測CPUコア: ", res$n_w, "\n物理変動幅: ", res$vol)
    })
    
    output$data_preview <- DT::renderDT({
      res <- audit_data(); req(res$df)
      DT::datatable(head(res$df, 10), options = list(dom = 't', scrollX = TRUE))
    })
  })
}

run_console_visual_audit()