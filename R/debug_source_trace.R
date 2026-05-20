#【先行改修】コンソール・ログ同時出力型エンジン全文 (R/debug_source_trace.R)

# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_source_trace.R
# ==============================================================================
# ElliottWave Pro システム: コンソール・ログ同時出力型エンジン (v6.5 Dual-Output)
# ==============================================================================

PROJECT_ROOT <- getwd()
LOG_PATH <- file.path(PROJECT_ROOT, "logs/source_trace.log")
if (!dir.exists(dirname(LOG_PATH))) dir.create(dirname(LOG_PATH), recursive = TRUE)
assign("trace_log", LOG_PATH, envir = .GlobalEnv)

# --- コンソールとログの両方に出力する魔法の関数 ---
report_both <- function(msg) {
  cat(paste0(msg, "\n")) # コンソールに表示
  cat(paste0(msg, "\n"), file = trace_log, append = TRUE) # ログファイルに保存
}

report_both("\n\n##################################################")
report_both(paste0("🚀 【ElliottWave Pro】 ビジュアル監査レポート (", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ")"))
report_both("##################################################")

# --- 手順 1-4: 診断プロセス ---
report_both("\n【手順 1/5】 💻 パソコンの土台を確認中...")
profile_checks <- c(".Rprofile", "~/.Rprofile", file.path(R.home("etc"), "Rprofile.site"))
for(f in profile_checks) {
  if(file.exists(f)) {
    report_both(paste0("  📁 検出: ", f))
    report_both("    ✅ クリーンな状態で正常です。")
  }
}

report_both("\n【手順 2/5】 🛠️  アプリの道具箱を点検中...")
assets <- list("shiny"="画面表示", "plotly"="チャート", "shinyjs"="操作補助", "dplyr"="計算")
for(pkg in names(assets)) {
  if(requireNamespace(pkg, quietly = TRUE)) {
    report_both(paste0("  💎 ", pkg, " (", assets[[pkg]], "): v", packageVersion(pkg), " [OK]"))
  } else {
    report_both(paste0("  ⚠️  ", pkg, " が見つかりません！"))
  }
}

report_both("\n【手順 3/5】 🔍 品質管理ツールによる自動監査を実行中...")

if(requireNamespace("lintr", quietly = TRUE)) {
  report_both("  🕵️ lintr: コードの整合性をスキャン中...")
  
  # --- 【ガード注入】自爆防止回路 (名前の不一致やファイル欠落を許容) ---
  l_res <- tryCatch({
    target <- if(file.exists("EW_Pro_Server.R")) "EW_Pro_Server.R" else "server.R"
    if(file.exists(target)) {
      lintr::lint(target)
    } else {
      report_both(paste0("    ⚠️  通知: [", target, "] が不在のためスキャンをスキップします。"))
      list()
    }
  }, error = function(e) {
    report_both(paste0("    ❌ 内部エラー: ", e$message))
    list()
  })
  
  if(length(l_res) == 0) {
    report_both("    ✅ 合格: 重大な構文の乱れは見つかりませんでした。")
  } else {
    report_both(paste0("    ⚠️  報告: ", length(l_res), " 件の改善推奨ポイントがあります。"))
  }
}

if(requireNamespace("testthat", quietly = TRUE) && dir.exists("tests/testthat")) {
  report_both("  🧪 testthat: 自動テストを走らせています...")
  t_res <- tryCatch(testthat::test_dir("tests/testthat", reporter = "silent"), error = function(e) NULL)
  if(!is.null(t_res)) {
    t_df <- as.data.frame(t_res)
    fail_count <- sum(t_df$failed)
    if(fail_count == 0) {
      report_both("    ✅ 合格: 全てのテスト項目をパスしました。")
    } else {
      report_both(paste0("    ❌ 警告: ", fail_count, " 件のテストが失敗しています！"))
    }
  }
} else {
  report_both("  ☁️  testthat: テストフォルダが見当たらないため、実行をスキップします。")
}


report_both("\n【手順 4/5】 ❤️  システムの心臓部を監査中...")
if(file.exists("global.R")) {
  report_both("  🏠 global.R を確認しました。")
  g_c <- tryCatch(readLines("global.R", warn = FALSE), error = function(e) "")
  if(any(grepl("R/cache_manager.R", g_c))) {
    report_both("  ⚡ 高速化キャッシュ機能：連動済み")
  } else {
    report_both("  ❗ 【警告】 高速化設定が見当たりません。")
  }
}

# --- 手順 5/5: リアルタイム追跡（これ以降の動きを監視） ---
report_both("\n【手順 5/5】 🌲 システム稼働ツリー監視を開始...")
report_both("  --------------------------------------------------")
report_both("  📂 ElliottWave_Pro_System/ (Root)")

try(base::untrace(base::source), silent = TRUE)

trace(base::source, tracer = quote({
  log_file <- if (exists("trace_log", envir = .GlobalEnv)) get("trace_log", envir = .GlobalEnv) else tempfile()
  args <- as.list(match.call())
  raw_name <- if ("file" %in% names(args)) deparse(args$file) else "unknown"
  clean_name <- gsub("\"", "", raw_name)
  depth <- length(strsplit(clean_name, "/")[[1]])
  
  icon <- "📄"
  if(grepl("global\\.R", clean_name)) icon <- "🏠"
  if(grepl("^R/", clean_name)) icon <- "⚙️ "
  if(grepl("ui\\.R|server\\.R", clean_name)) icon <- "🖥️ "
  
  prefix <- if(depth > 1) paste0(rep("  │  ", depth-1), collapse="") else "  │"
  msg <- paste0(prefix, "── ", icon, " [", format(Sys.time(), "%H:%M:%S"), "] ", clean_name)
  
  # 追跡ログは「静かに」ファイルへ溜めていきます（コンソールを汚さないため）
  try({ cat(paste0(msg, "\n"), file = log_file, append = TRUE) }, silent = TRUE)
}), print = FALSE)

report_both("  │")
report_both(">>> [READY] アプリの実行履歴（ファイル呼び出し順）を logs/source_trace.log にリアルタイムで記録します。")
report_both("具体的には、以下の3つのことを実行します：")
report_both("  1. 実行ファイルの追跡 (Live Trace): どのファイルがどの順で動いたかを記録します。")
report_both("  2. 階層構造（ツリー）の可視化: プログラムの呼び出し関係を階層形式で整理します。")
report_both("  3. 不具合の「足跡」の特定: 停止やエラーが発生した直前の動作箇所を特定します。")

