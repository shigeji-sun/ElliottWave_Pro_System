# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_source_trace.R
# ==============================================================================
# ElliottWave Pro システム: 統合監査・階層追跡エンジン (v5.5 Full Audit)
# ==============================================================================

PROJECT_ROOT <- getwd()
LOG_PATH <- file.path(PROJECT_ROOT, "logs/source_trace.log")
if (!dir.exists(dirname(LOG_PATH))) dir.create(dirname(LOG_PATH), recursive = TRUE)
assign("trace_log", LOG_PATH, envir = .GlobalEnv)

# 読みやすい形式で書き出すための関数
write_report <- function(msg) {
  cat(paste0(msg, "\n"), file = trace_log, append = TRUE)
}

write_report("\n\n==================================================")
write_report(paste0("📊 【ElliottWave Pro】 システム統合監査レポート (", as.character(Sys.time()), ")"))
write_report("==================================================")

# --- 手順 1/5: 土台（PC環境）のあぶり出し ---
write_report("\n【手順 1/5】 パソコンの起動設定を監査中...")
profile_checks <- c(".Rprofile", "~/.Rprofile", file.path(R.home("etc"), "Rprofile.site"))
for(f in profile_checks) {
  if(file.exists(f)) {
    write_report(paste0("  📢 設定ファイルを検知: ", f))
    content <- readLines(f, warn = FALSE)
    if(any(grepl("trace\\(source", content))) {
      write_report("    ❌ [不具合] このファイルに古い追跡命令が混入しています！削除が必要です。")
    } else {
      write_report("    ✅ [正常] 中身はクリーンです。")
    }
  }
}

# --- 手順 2/5: 資産（パッケージ）のあぶり出し ---
write_report("\n【手順 2/5】 アプリ用パッケージ資産を監査中...")
assets <- list("shiny"="画面基盤", "plotly"="グラフ", "shinyjs"="操作補助", "dplyr"="計算")
for(pkg in names(assets)) {
  if(requireNamespace(pkg, quietly = TRUE)) {
    write_report(paste0("  ✅ [正常] ", pkg, " (", assets[[pkg]], "): v", packageVersion(pkg)))
  } else {
    write_report(paste0("  ❌ [不具合] ", pkg, " (", assets[[pkg]], "): 見当たりません！要インストール。"))
  }
}

# --- 手順 3/5: 品質管理ツールのあぶり出し ---
write_report("\n【手順 3/5】 品質管理ツール (Quality Tools) を監査中...")
q_tools <- c("devtools", "testthat", "lintr", "styler")
for(t in q_tools) {
  if(requireNamespace(t, quietly = TRUE)) {
    write_report(paste0("  ✅ [正常] ", t, " が利用可能です。"))
    if(t == "testthat" && !dir.exists("tests")) {
      write_report("    ⚠️  [注意] testthat はありますが、tests フォルダがありません。")
    }
  } else {
    write_report(paste0("  ❌ [不具合] ", t, " が見当たりません。プロ品質維持のために導入を推奨。"))
  }
}

# --- 手順 4/5: 心臓部（global.R）のあぶり出し ---
write_report("\n【手順 4/5】 アプリの心臓部（global.R）の整合性を監査中...")
if(file.exists("global.R")) {
  write_report("  ✅ [正常] global.R を確認。")
  g_c <- readLines("global.R", warn = FALSE)
  if(!any(grepl("source\\(R/cache_manager.R", g_c))) {
    write_report("  ⚠️  [注意] 倉庫番（キャッシュ機能）の読み込み設定が不足している可能性があります。")
  }
} else {
  write_report("  ❌ [不具合] global.R が不在です！アプリは起動できません。")
}

# --- 手順 5/5: 実行階層（ツリー）のあぶり出し ---
write_report("\n【手順 5/5】 実行時の階層構造（ツリー）の監視を開始します...")
write_report("  ElliottWave_Pro_System/ (Root)")

try(base::untrace(base::source), silent = TRUE)

# ツリー形式で実行ファイルを記録するロジック
trace(base::source, tracer = quote({
  log_file <- if (exists("trace_log", envir = .GlobalEnv)) get("trace_log", envir = .GlobalEnv) else tempfile()
  args <- as.list(match.call())
  raw_name <- if ("file" %in% names(args)) deparse(args$file) else "unknown"
  
  clean_name <- gsub("\"", "", raw_name)
  depth <- length(strsplit(clean_name, "/")[[1]])
  prefix <- if(depth > 1) paste0(rep("  │  ", depth-1), collapse="") else "  │"
  
  try({
    cat(paste0(prefix, "── [実行] ", clean_name, "\n"), file = log_file, append = TRUE)
  }, silent = TRUE)
}), print = FALSE)

write_report("  │")
write_report("--- 監査レポート 初期診断 終了 ---")
write_report("--- (これより下は実行時のログがツリー形式で追記されます) ---\n")

cat(">>> [OK] 全文診断・階層追跡エンジンが始動しました。\n")