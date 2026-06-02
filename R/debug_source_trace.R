# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_source_trace.R
if (!exists(".AUDIT_DONE")) {
  assign(".AUDIT_DONE", TRUE, envir = .GlobalEnv)
  PROJECT_ROOT <- getwd()
  LOG_PATH <- file.path(PROJECT_ROOT, "logs/source_trace.log")
  if (!dir.exists(dirname(LOG_PATH))) dir.create(dirname(LOG_PATH), recursive = TRUE)
  assign("trace_log", LOG_PATH, envir = .GlobalEnv)
  try(base::untrace(base::source), silent = TRUE)
  trace(base::source, tracer = quote({
    log_file <- if (exists("trace_log", envir = .GlobalEnv)) get("trace_log", envir = .GlobalEnv) else tempfile()
    args <- as.list(match.call())
    raw_name <- if ("file" %in% names(args)) deparse(args$file) else "unknown"
    clean_name <- gsub("\"", "", raw_name)
    msg <- paste0("── 📄 [", format(Sys.time(), "%H:%M:%S"), "] ", clean_name)
    try({ cat(paste0(msg, "\n"), file = log_file, append = TRUE) }, silent = TRUE)
  }), print = FALSE)
  cat(">>> [OK] コンプリート品質監査エンジン始動。logs/source_trace.log を確認してください。\n")
}