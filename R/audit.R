# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/audit.R

# --- [1] Hierarchical diagram (collapsible HTML) ---
generate_hierarchy_html <- function(path) {
  all_files <- list.files(path, recursive = TRUE, full.names = FALSE)
  if(length(all_files) == 0) return(shiny::tags$div("❌ ファイルが見つかりません"))
  top_dirs <- sort(unique(dirname(all_files))); top_dirs <- top_dirs[top_dirs != "."]
  root_files <- sort(all_files[dirname(all_files) == "."])
  
  shiny::tagList(
    shiny::tags$div(style = "font-family: 'Meiryo', sans-serif; background: #ffffff; padding: 15px; border: 1px solid #ddd; border-radius: 8px;",
                    lapply(root_files, function(f) shiny::tags$div(style = "margin-bottom: 5px; color: #555;", paste0("📄 ", f))),
                    lapply(top_dirs, function(d) {
                      sub_files <- all_files[dirname(all_files) == d]
                      shiny::tags$details(
                        style = "margin-top: 8px; border-left: 2px solid #eee; padding-left: 10px;",
                        shiny::tags$summary(style = "cursor: pointer; color: #007bff; font-weight: bold; outline: none;", 
                                            paste0("📁 ", d, "/ (クリックで開閉)")),
                        shiny::tags$ul(style = "list-style-type: none; padding-left: 15px; margin-top: 5px;",
                                       lapply(sub_files, function(sf) shiny::tags$li(style = "color: #666; font-size: 0.9em;", paste0("└── 📄 ", basename(sf))))
                        )
                      )
                    })
    )
  )
}

# --- [2] ピンポイント事故記録（余計なノイズをカットして行数を特定） ---
capture_pinpoint_error <- function(e, context = "System") {
  calls <- sys.calls()
  trace_info <- "【物理的追跡記録】\n"
  found <- FALSE
  for (i in rev(seq_along(calls))) {
    src <- attr(calls[[i]], "srcref")
    if (!is.null(src)) {
      src_file <- basename(attr(src, "srcfile")$filename)
      if (grepl("\\.R$", src_file)) {
        src_line <- src[1]
        call_str <- capture.output(print(calls[[i]]))[1]
        trace_info <- paste0(trace_info, sprintf("🚩 [%s : %d行目] で事故発生 -> %s\n", src_file, src_line, call_str))
        found <- TRUE; break
      }
    }
  }
  log_entry <- sprintf("========================================\n[時刻] %s\n[箇所] %s\n[理由] %s\n%s",
                       format(Sys.time(), "%Y-%m-%d %H:%M:%S"), context, e$message, trace_info)
  log_path <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/logs/crash_trace.log"
  if(!dir.exists(dirname(log_path))) dir.create(dirname(log_path), recursive = TRUE)
  write(log_entry, log_path, append = TRUE)
}

# --- [3] 監査UI ---
EW_Pro_AuditUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tabsetPanel(
      shiny::tabPanel("🌲 階層構造図", shiny::uiOutput(ns("hierarchy_tree_ui"))),
      shiny::tabPanel("🧪 監査ログ", shiny::verbatimTextOutput(ns("check_log_display"))),
      shiny::tabPanel("🚨 ピンポイント事故記録", 
                      shiny::actionButton(ns("refresh_trace"), "最新の事故記録を読み込む", icon=shiny::icon("sync")),
                      shiny::verbatimTextOutput(ns("traceback_display")))
    )
  )
}

# --- [4] 監査サーバー ---
EW_Pro_AuditServer <- function(id, constraints) {
  base_dir <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
  shiny::moduleServer(id, function(input, output, session) {
    output$hierarchy_tree_ui <- shiny::renderUI({ generate_hierarchy_html(base_dir) })
    output$check_log_display <- shiny::renderText({
      target <- file.path(base_dir, "logs/check_result.txt")
      if (file.exists(target)) paste(readLines(target, warn = FALSE), collapse = "\n")
      else "✅ 監査ログ待機中..."
    })
    output$traceback_display <- shiny::renderText({
      input$refresh_trace
      target <- file.path(base_dir, "logs/crash_trace.log")
      if (file.exists(target)) paste(tail(readLines(target, warn = FALSE), 100), collapse = "\n")
      else "🛡️ 不具合は検知されていません。"
    })
  })
}
