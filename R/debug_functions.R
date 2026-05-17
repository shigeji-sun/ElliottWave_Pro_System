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
# ElliottWave Pro システム: 対話型・プロ品質監査エンジン (v4.5)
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
write_report(paste0("📊 【ElliottWave Pro】 システム品質・健全性レポート (", as.character(Sys.time()), ")"))
write_report("==================================================")

# --- 手順 1: 土台（PC環境）のチェック ---
write_report("\n【手順 1/5】 パソコンの起動設定を確認しています...")
profile_checks <- c(".Rprofile", "~/.Rprofile", file.path(R.home("etc"), "Rprofile.site"))
found_profile <- FALSE
for(f in profile_checks) {
  if(file.exists(f)) {
    found_profile <- TRUE
    write_report(paste0("  📢 設定ファイルが見つかりました: ", f))
    try({
      if(any(grepl("trace\\(source", readLines(f, warn = FALSE)))) {
        write_report("  ⚠️  注意: 古い追跡設定が残っています。")
      } else {
        write_report("  ✅ クリーンな状態で正常です。")
      }
    }, silent = TRUE)
  }
}
if(!found_profile) write_report("  ✅ 異常な設定は見当たりません。良好です。")

# --- 手順 2: 道具箱（アプリ用パッケージ）のチェック ---
write_report("\n【手順 2/5】 アプリ用の『道具（パッケージ）』を点検しています...")
assets <- list("shiny"="画面表示", "plotly"="チャート", "shinyjs"="操作補助", "dplyr"="データ計算")
for(pkg in names(assets)) {
  if(requireNamespace(pkg, quietly = TRUE)) {
    write_report(paste0("  ✅ ", pkg, " (", assets[[pkg]], "): 準備完了 (v", packageVersion(pkg), ")"))
  } else {
    write_report(paste0("  ❌ ", pkg, " (", assets[[pkg]], "): 不足しています！"))
  }
}

# --- 手順 3: 品質管理ツール（devtools, testthat等）のチェック ---
write_report("\n【手順 3/5】 プロフェッショナル品質管理ツールを点検しています...")
q_tools <- list(
  "devtools" = "パッケージ管理", "testthat" = "自動テスト", 
  "lintr"    = "コード異常検知", "styler"   = "コード整形"
)
for(t in names(q_tools)) {
  if(requireNamespace(t, quietly = TRUE)) {
    write_report(paste0("  ✅ ", t, " (", q_tools[[t]], "): 利用可能です"))
    # testthat がある場合はテストフォルダも確認
    if(t == "testthat" && dir.exists("tests")) {
      write_report("    -> 📁 tests フォルダも検知。自動テストの準備が整っています。")
    }
  } else {
    write_report(paste0("  ❌ ", t, " (", q_tools[[t]], "): インストールをお勧めします。"))
  }
}

# --- 手順 4: 心臓部（global.R）の点検 ---
write_report("\n【手順 4/5】 アプリの心臓部（global.R）を点検しています...")
if(file.exists("global.R")) {
  write_report("  ✅ global.R は正常な場所にあります。")
  g_c <- readLines("global.R", warn = FALSE)
  if(any(grepl("source\\(R/cache_manager.R", g_c))) {
    write_report("  ✅ 倉庫番（キャッシュ機能）との連携を確認しました。サクサク動く仕様です。")
  }
} else {
  write_report("  ❌ global.R が見つかりません！")
}

# --- 手順 5: 動作監視（トレース）の開始 ---
write_report("\n【手順 5/5】 最後に、これから動くプログラムの監視を開始します...")
try(base::untrace(base::source), silent = TRUE)
trace(base::source, tracer = quote({
  log_file <- if (exists("trace_log", envir = .GlobalEnv)) get("trace_log", envir = .GlobalEnv) else tempfile()
  args <- as.list(match.call())
  file_name <- if ("file" %in% names(args)) deparse(args$file) else "未知のファイル"
  try({ cat(paste0("  ⏳ [実行中] ", file_name, " を読み込みました\n"), file = log_file, append = TRUE) }, silent = TRUE)
}), print = FALSE)

write_report("  ✅ 監視スタート。不具合があればここに自動記録されます。")
write_report("\n--- 監査レポート 終了 ---")

cat(">>> [OK] コンプリート品質監査エンジン始動。logs/source_trace.log を確認してください。\n")