# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_source_trace.R
if (!exists(".AUDIT_DONE")) {
  assign(".AUDIT_DONE", TRUE, envir = .GlobalEnv)
  PROJECT_ROOT <- getwd()
  LOG_PATH <- file.path(PROJECT_ROOT, "logs/source_trace.log")
  if (!dir.exists(dirname(LOG_PATH))) dir.create(dirname(LOG_PATH), recursive = TRUE)
  assign("trace_log", LOG_PATH, envir = .GlobalEnv)
  
  # 既存のトレースを無音でクリア
  invisible(capture.output(suppressMessages(try(base::untrace(base::source), silent = TRUE))))
  
  # 監視開始（画面への出力を完全トラップしつつ、ファイル追跡機能は100%継続）
  invisible(capture.output(suppressMessages(
    trace(base::source, tracer = quote({
      log_file <- if (exists("trace_log", envir = .GlobalEnv)) get("trace_log", envir = .GlobalEnv) else tempfile()
      args <- as.list(match.call())
      file_name <- if ("file" %in% names(args)) deparse(args$file) else "未知のファイル"
      try({ cat(paste0("  ⏳ [実行中] ", file_name, " を読み込みました\n"), file = log_file, append = TRUE) }, silent = TRUE)
    }), print = FALSE)
  )))
  
  cat(">>> [OK] コンプリート品質監査エンジン始動。logs/source_trace.log を確認してください。\n")
}