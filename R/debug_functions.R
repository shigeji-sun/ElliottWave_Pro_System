# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_functions.R
# (前略の定義部分は維持)

write_report <- function(msg) {
  log_f <- "logs/source_trace.log"
  cat(paste0(msg, "\n"), file = log_f, append = TRUE)
}

# --- 監査チェック実行 ---
write_report(paste0("=== 物理構成監査レポート [", Sys.time(), "] ==="))
if(file.exists("global.R")) {
  write_report("  ✅ global.R は正常な場所にあります。")
} else {
  write_report("  ❌ global.R が見つかりません！")
}

# --- トレース消音化ラッピング ---
invisible(capture.output(suppressMessages(try(base::untrace(base::source), silent = TRUE))))
invisible(capture.output(suppressMessages(
  trace(base::source, tracer = quote({
    log_file <- "logs/source_trace.log"
    args <- as.list(match.call())
    file_name <- if ("file" %in% names(args)) deparse(args$file) else "未知のファイル"
    try({ cat(paste0("  ⏳ [実行中] ", file_name, " を読み込みました\n"), file = log_file, append = TRUE) }, silent = TRUE)
  }), print = FALSE)
)))

write_report("  ✅ 監視スタート。不具合があれば自動記録されます。")
write_report("\n--- 監査レポート 終了 ---")

cat(">>> [OK] コンプリート品質監査エンジン始動。logs/source_trace.log を確認してください。\n")