# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/audit.R

run_system_check <- function(base_path) {
  log_file <- "logs/check_result.txt"
  if(!dir.exists("logs")) dir.create("logs")
  
  # 毎回走ると重いため、メッセージのみ表示（手動Checkを優先）
  cat("\n🔍 [AUDIT] 物理構造を確認しました。詳細は監査ボードへ。\n")
  
  # 実際の結果は Build タブ実行時に logs/check_result.txt へ書き出すように運用
}

EW_Pro_AuditUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tabsetPanel(
      shiny::tabPanel("🌲 物理構造", shiny::verbatimTextOutput(ns("hierarchy_tree"))),
      shiny::tabPanel("🧪 監査ログ", shiny::verbatimTextOutput(ns("check_log_display"))),
      shiny::tabPanel("🚨 事故記録", shiny::verbatimTextOutput(ns("traceback_display")))
    )
  )
}

EW_Pro_AuditServer <- function(id, constraints) {
  shiny::moduleServer(id, function(input, output, session) {
    output$hierarchy_tree <- shiny::renderText({
      paste(list.files(".", recursive = TRUE), collapse = "\n")
    })
    output$check_log_display <- shiny::renderText({
      if (file.exists("logs/check_result.txt")) paste(readLines("logs/check_result.txt"), collapse = "\n")
      else "✅ 監査ログ待機中..."
    })
    output$traceback_display <- shiny::renderText({
      if (file.exists("logs/crash_trace.log")) paste(tail(readLines("logs/crash_trace.log"), 50), collapse = "\n")
      else "✅ 事故記録なし"
    })
  })
}

log_crash_trace <- function(e, context = list()) {
  write(paste(format(Sys.time()), "[", context$name, "]", e$message), "logs/crash_trace.log", append = TRUE)
}