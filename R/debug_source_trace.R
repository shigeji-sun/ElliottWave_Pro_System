# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_source_trace.R
# ==============================================================================
# ElliottWave Pro システム: 環境監査・統合デバッグエンジン (正規化版)
# ==============================================================================

PROJECT_ROOT <- getwd()
LOG_PATH <- file.path(PROJECT_ROOT, "logs/source_trace.log")
if (!dir.exists(dirname(LOG_PATH))) dir.create(dirname(LOG_PATH), recursive = TRUE)
assign("trace_log", LOG_PATH, envir = .GlobalEnv)

cat("\n==== [DEBUG START] 環境および追跡エンジンの監査 ====\n", file = trace_log, append = TRUE)

# --- 1. 環境の歪みをあぶり出す (しげじい様ご提示の監査ロジック) ---
profile_checks <- c(".Rprofile", "~/.Rprofile", file.path(R.home("etc"), "Rprofile.site"))
results <- file.exists(profile_checks)

cat("監査結果:\n", file = trace_log, append = TRUE)
for(i in seq_along(profile_checks)) {
  status <- if(results[i]) "[存在]" else "[なし]"
  cat(paste0("  ", status, " ", profile_checks[i], "\n"), file = trace_log, append = TRUE)
  
  # もし設定ファイルが存在する場合、その中身をログに記録し、不具合の種を特定します
  if(results[i]) {
    try({
      content <- readLines(profile_checks[i], warn = FALSE)
      if(any(grepl("trace\\(source", content))) {
        cat("    ⚠️ 警告: このファイル内に古い trace 命令が混入しています！\n", file = trace_log, append = TRUE)
      }
    }, silent = TRUE)
  }
}

# --- 2. 追跡エンジンの正規化 (エラーを未然に防ぐ保護付き) ---
# 古い追跡を強制解除してから、現在の環境に適合した新しい追跡を開始します
try(base::untrace(base::source), silent = TRUE)

trace(base::source, tracer = quote({
  log_file <- if (exists("trace_log", envir = .GlobalEnv)) get("trace_log", envir = .GlobalEnv) else tempfile()
  args <- as.list(match.call())
  file_name <- if ("file" %in% names(args)) deparse(args$file) else "unknown"
  try({
    cat(paste0("[", as.character(Sys.time()), "] source( ", file_name, " )\n"), file = log_file, append = TRUE)
  }, silent = TRUE)
}), print = FALSE)

cat(">>> [OK] 正規デバッグエンジン始動 (logs/source_trace.log に監査結果を記録しました)\n")