# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/audit.R

# --- [1] 階層小僧図（折り畳み式HTMLツリー）生成 ---
generate_hierarchy_html <- function(path) {
  all_files <- list.files(path, recursive = TRUE, full.names = FALSE)
  if(length(all_files) == 0) return(shiny::tags$div("❌ ファイルが見つかりません"))
  
  # 最上位フォルダとファイルの分離
  top_dirs <- unique(dirname(all_files))
  top_dirs <- top_dirs[top_dirs != "."]
  root_files <- all_files[dirname(all_files) == "."]
  
  shiny::tagList(
    shiny::tags$div(style = "font-family: 'Consolas', monospace; background: #f8f9fa; padding: 10px; border-radius: 5px;",
                    # ルート直下のファイル
                    lapply(root_files, function(f) {
                      shiny::tags$div(style = "margin-left: 15px;", paste0("📄 ", f))
                    }),
                    # 各フォルダを折り畳み（details）として実装
                    lapply(sort(top_dirs), function(d) {
                      sub_files <- all_files[dirname(all_files) == d]
                      shiny::tags$details(
                        style = "margin-left: 5px; margin-top: 5px;",
                        shiny::tags$summary(style = "cursor: pointer; color: #2c3e50; font-weight: bold;", paste0("📁 ", d, "/")),
                        shiny::tags$ul(style = "list-style-type: none; padding-left: 20px;",
                                       lapply(sub_files, function(sf) {
                                         shiny::tags$li(paste0("└── 📄 ", basename(sf)))
                                       })
                        )
                      )
                    })
    )
  )
}

# --- [2] ピンポイント行数特定（○○行目の何がどうした！） ---
capture_pinpoint_error <- function(e, context = "System") {
  calls <- sys.calls()
  trace_info <- "【物理的追跡記録】\n"
  
  # スタックを解析して「ファイル名と行数」を抽出
  found <- FALSE
  for (i in rev(seq_along(calls))) {
    src <- attr(calls[[i]], "srcref")
    if (!is.null(src)) {
      src_file <- basename(attr(src, "srcfile")$filename)
      src_line <- src[1] # 開始行
      call_str <- capture.output(print(calls[[i]]))[1]
      trace_info <- paste0(trace_info, sprintf("🚩 [%s : %d行目] 付近で事故発生 -> %s\n", src_file, src_line, call_str))
      found <- TRUE
      break # 最初に見つかった（最新の）ユーザーコードで止める
    }
  }
  
  if(!found) trace_info <- paste0(trace_info, " -> (システム内部関数のため行数特定不可)\n")
  
  log_entry <- sprintf(
    "========================================\n[時刻] %s\n[箇所] %s\n[致命的理由] %s\n%s",
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"), context, e$message, trace_info
  )
  
  log_path <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/logs/crash_trace.log"
  if(!dir.exists(dirname(log_path))) dir.create(dirname(log_path), recursive = TRUE)
  write(log_entry, log_path, append = TRUE)
}

# --- [3] UI定義 ---
EW_Pro_AuditUI <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tabsetPanel(
      shiny::tabPanel("🌲 階層小僧図", shiny::uiOutput(ns("hierarchy_tree_ui"))),
      shiny::tabPanel("🧪 監査ログ", shiny::verbatimTextOutput(ns("check_log_display"))),
      shiny::tabPanel("🚨 ピンポイント事故記録", 
                      shiny::actionButton(ns("refresh_trace"), "最新の事故を確認", icon=shiny::icon("sync")),
                      shiny::verbatimTextOutput(ns("traceback_display")))
    )
  )
}

# --- [4] サーバー定義 ---
EW_Pro_AuditServer <- function(id, constraints) {
  base_dir <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
  shiny::moduleServer(id, function(input, output, session) {
    # 🌲 折り畳みツリー表示
    output$hierarchy_tree_ui <- shiny::renderUI({ generate_hierarchy_html(base_dir) })
    
    # 🧪 監査ログ表示
    output$check_log_display <- shiny::renderText({
      target <- file.path(base_dir, "logs/check_result.txt")
      if (file.exists(target)) paste(readLines(target, warn = FALSE), collapse = "\n")
      else "✅ 監査ログ待機中... (起動時に生成されます)"
    })
    
    # 🚨 ピンポイント事故表示
    output$traceback_display <- shiny::renderText({
      input$refresh_trace
      target <- file.path(base_dir, "logs/crash_trace.log")
      if (file.exists(target)) paste(tail(readLines(target, warn = FALSE), 100), collapse = "\n")
      else "✅ 事故記録なし"
    })
  })
}