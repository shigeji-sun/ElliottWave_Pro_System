# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_source_trace.R
# ==============================================================================
# ElliottWave Pro システム: 正規デバッグ・トレースエンジン (v2.0)
# ==============================================================================
# この「わかりやすい表記」の特長
# 「何をしているか」を明示: 【手順 1/4】 のように、現在どの段階のチェックをしているかを日本語で説明します。
# 専門用語を翻訳: 単に plotly と書くのではなく (チャート描画) と補足することで、どの機能に問題があるのか直感的にわかります。
# 判定を明確化: ✅ (正常) か ⚠️ (注意) か ❌ (異常) かを、アイコンを使ってはっきりと示します。
# 具体的なアドバイス: 問題があった際に「次に何をすべきか」を日本語のメッセージとして残します。

# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_source_trace.R
# ==============================================================================
# ElliottWave Pro システム: 対話型・環境健全性レポートエンジン (v4.0)
# ==============================================================================

PROJECT_ROOT <- getwd()
LOG_PATH <- file.path(PROJECT_ROOT, "logs/source_trace.log")
if (!dir.exists(dirname(LOG_PATH))) dir.create(dirname(LOG_PATH), recursive = TRUE)
assign("trace_log", LOG_PATH, envir = .GlobalEnv)

# --- 読みやすいレポート形式での書き出し ---
write_report <- function(msg) {
  cat(paste0(msg, "\n"), file = trace_log, append = TRUE)
}

write_report("\n\n==================================================")
write_report(paste0("📊 【ElliottWave Pro】 システム健全性レポート (", as.character(Sys.time()), ")"))
write_report("==================================================")

# --- 手順 1: 土台（PC環境）のチェック ---
write_report("\n【手順 1/4】 パソコンの起動設定を確認しています...")
profile_checks <- c(".Rprofile", "~/.Rprofile", file.path(R.home("etc"), "Rprofile.site"))
found_profile <- FALSE
for(f in profile_checks) {
  if(file.exists(f)) {
    found_profile <- TRUE
    write_report(paste0("  📢 設定ファイルが見つかりました: ", f))
    try({
      if(any(grepl("trace\\(source", readLines(f, warn = FALSE)))) {
        write_report("  ⚠️  注意: 古い追跡設定が残っています。起動時にエラーが出る場合はここを修正します。")
      } else {
        write_report("  ✅ このファイルの中身はクリーンで、正常です。")
      }
    }, silent = TRUE)
  }
}
if(!found_profile) write_report("  ✅ 異常な起動設定は見当たりません。真っさらな良い状態です。")

# --- 手順 2: 道具箱（パッケージ資産）のチェック ---
write_report("\n【手順 2/4】 アプリを動かすための『道具（パッケージ）』を点検しています...")
assets <- list(
  "shiny" = "画面表示の基本", "plotly" = "チャート描画", 
  "shinyjs" = "ボタン操作の補助", "dplyr" = "データ計算"
)
for(pkg in names(assets)) {
  if(requireNamespace(pkg, quietly = TRUE)) {
    write_report(paste0("  ✅ ", pkg, " (", assets[[pkg]], "): 準備完了 (v", packageVersion(pkg), ")"))
  } else {
    write_report(paste0("  ❌ ", pkg, " (", assets[[pkg]], "): 見当たりません！インストールが必要です。"))
  }
}

# --- 手順 3: 心臓部（global.R）の繋がりをチェック ---
write_report("\n【手順 3/4】 アプリの心臓部（global.R）の繋がりを点検しています...")
if(file.exists("global.R")) {
  write_report("  ✅ global.R は正しい場所にあります。")
  g_content <- readLines("global.R", warn = FALSE)
  if(any(grepl("source\\(R/cache_manager.R", g_content))) {
    write_report("  ✅ 倉庫番（キャッシュ機能）との連携もバッチリです。")
  }
} else {
  write_report("  ❌ global.R が見つかりません！アプリが起動できない可能性があります。")
}

# --- 手順 4: 動作の監視（トレース）を開始 ---
write_report("\n【手順 4/4】 最後に、これから動くプログラムの監視を開始します...")
try(base::untrace(base::source), silent = TRUE)
trace(base::source, tracer = quote({
  log_file <- if (exists("trace_log", envir = .GlobalEnv)) get("trace_log", envir = .GlobalEnv) else tempfile()
  args <- as.list(match.call())
  file_name <- if ("file" %in% names(args)) deparse(args$file) else "未知のファイル"
  try({
    cat(paste0("  ⏳ [実行中] ", file_name, " を読み込みました\n"), file = log_file, append = TRUE)
  }, silent = TRUE)
}), print = FALSE)

write_report("  ✅ 監視スタート。不具合があればここに自動的に記録されます。")
write_report("\n--- 監査レポート 終了 ---")

cat(">>> [OK] 対話型デバッグエンジン始動。ログ(logs/source_trace.log)を確認してください。\n")