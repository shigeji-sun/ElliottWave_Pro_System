# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_source_trace.R
# ==============================================================================
# ElliottWave Pro システム: 正規デバッグ・トレースエンジン (v2.0)
# ==============================================================================

# 1. ログ保存環境の整備
PROJECT_ROOT <- getwd()
LOG_DIR <- file.path(PROJECT_ROOT, "logs")
if (!dir.exists(LOG_DIR)) dir.create(LOG_DIR, recursive = TRUE)

# ログファイルへの絶対パスを定義し、グローバル環境に常駐させます
trace_log_path <- file.path(LOG_DIR, "source_trace.log")
assign("trace_log", trace_log_path, envir = .GlobalEnv)

# 初期ログの書き込み
cat("\n\n==================================================", file = trace_log, append = TRUE)
cat("\n[TRACE START]", as.character(Sys.time()), file = trace_log, append = TRUE)
cat("\nRoot:", PROJECT_ROOT, file = trace_log, append = TRUE)
cat("\n==================================================\n", file = trace_log, append = TRUE)

# 2. source() 関数の追跡設定
if ("source" %in% methods::getGenerics()) {
  try(untrace(base::source), silent = TRUE)
}

# 追跡ロジックの注入
trace(base::source, tracer = quote({
  # 安全装置: trace_log 変数が万が一消えていてもクラッシュさせない保護
  current_log <- if (exists("trace_log", envir = .GlobalEnv)) get("trace_log", envir = .GlobalEnv) else tempfile()
  args <- as.list(match.call())
  file_name <- if ("file" %in% names(args)) deparse(args$file) else "unknown_file"
  try({
    cat(paste0("[", as.character(Sys.time()), "] source( ", file_name, " )\n"), file = current_log, append = TRUE)
  }, silent = TRUE)
}), print = FALSE)

cat(">>> [OK] デバッグエンジンが始動しました (logs/source_trace.log に記録中)\n")