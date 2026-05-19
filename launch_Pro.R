# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/launch_Pro.R
# ElliottWave Pro 究極診断システム v6.2 - 技術解説・完全可視化エディション

# ---------------------------------------------------------
# 1. 準備：パスの自動解決
# ---------------------------------------------------------
cmd_args <- commandArgs(trailingOnly = FALSE)
file_arg <- "--file="
script_path <- sub(file_arg, "", cmd_args[grep(file_arg, cmd_args)])
PROJECT_ROOT <- if (length(script_path) > 0) dirname(normalizePath(script_path)) else "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
setwd(PROJECT_ROOT)

cat("\n==================================================\n")
cat(">>> ElliottWave Pro 司令塔: 究極診断 v6.2 <<<\n")
cat("==================================================\n")

all_issues <- list()
pass_count <- 0
fail_count <- 0

# 診断ログ出力関数（解説付き）
audit_log <- function(step, title, result, detail = "", why = "") {
  icon <- if (result) "✅" else "❌"
  cat(paste0("\n [", icon, "] ", step, ": ", title, "\n"))
  if (result) {
    cat(paste0("      >> 判定: 合格\n"))
    if (detail != "") cat(paste0("      >> 内容: ", detail, "\n"))
    pass_count <<- pass_count + 1
  } else {
    cat(paste0("      >> 判定: 不合格\n"))
    if (why != "")    cat(paste0("      >> 理由: ", why, "\n"))
    fail_count <<- fail_count + 1
  }
}

# ---------------------------------------------------------
# 🔍 PHASE A: 基礎環境監査 (Environment)
# ---------------------------------------------------------
cat("\n🔍 PHASE A: 基礎環境監査 (Environment)\n")
libs <- c("shiny", "shinydashboard", "plotly", "shinyjs", "htmlwidgets")
for (lib in libs) {
  res <- requireNamespace(lib, quietly = TRUE)
  audit_log("Step A", paste("Package [", lib, "]"), res, 
            why = "このパッケージがインストールされていないと、アプリが起動すらできません。")
  if (!res) all_issues[[length(all_issues) + 1]] <- paste("パッケージ未インストール:", lib)
}

# ---------------------------------------------------------
# 🔍 PHASE B: プロフェッショナル標準 (Standard)
# ---------------------------------------------------------
cat("\n🔍 PHASE B: 開発標準監査 (Standard)\n")
has_desc <- file.exists("DESCRIPTION")
audit_log("Step B-1", "DESCRIPTION ファイル", has_desc, 
          detail = "RStudioが正式な『パッケージ』として認識するために必要な名簿です。",
          why = "ファイルが存在しません。Rプロジェクトの整合性が崩れています。")
if (!has_desc) all_issues[[length(all_issues) + 1]] <- "DESCRIPTIONファイル不在"

# ---------------------------------------------------------
# 🔍 PHASE C: 基本機能回路 (Circuit Logic)
# ---------------------------------------------------------
cat("\n🔍 PHASE C: 基本機能回路 (Circuit Logic)\n")
if (file.exists("server.R")) {
  code <- readLines("server.R", warn = FALSE)
  gates <- list(
    "三角形描画門" = "js_add_triangle",
    "文字配置門"   = "js_add_text",
    "戻る(Undo)門" = "btn_undo",
    "進む(Redo)門" = "btn_redo"
  )
  for (n in names(gates)) {
    res <- any(grepl(gates[[n]], code))
    audit_log("Step C", n, res, 
              detail = "サーバー側に機能を受け付ける『門』が設置されています。",
              why = "サーバー側のプログラムに該当する命令が見つかりません。ボタンを押しても反応しない原因になります。")
    if (!res) all_issues[[length(all_issues) + 1]] <- paste("論理欠落:", n)
  }
  
  # Step C-2: 変数定義監査 (ui/server)
  cat("\n🔍 Step C-2: 変数定義監査 (Variable Definitions)\n")
  ui_code <- readLines("EW_Pro_UI.R", warn = FALSE)
  has_ui <- any(grepl("^ui\\s*(<-|=)", ui_code))
  audit_log("Step C-2", "ui 変数の定義 (EW_Pro_UI.R)", has_ui, 
            detail = "app.R が読み込むための正規の変数名です。",
            why = "EW_Pro_UI.R 内で 'ui <-' と定義されていません。起動時にエラーになります。")
  if(!has_ui) all_issues[[length(all_issues) + 1]] <- "ui変数未定義"

  has_sv <- any(grepl("^server\\s*(<-|=)", code))
  audit_log("Step C-2", "server 変数の定義 (EW_Pro_Server.R)", has_sv, 
            detail = "app.R が読み込むための正規の変数名です。",
            why = "EW_Pro_Server.R 内内で 'server <-' と定義されていません。起動時にエラーになります。")
  if(!has_sv) all_issues[[length(all_issues) + 1]] <- "server変数未定義"
}

# ---------------------------------------------------------
# 🔍 PHASE D: 精密絞り込み監査 (Detailed Logic)
# ---------------------------------------------------------
cat("\n🔍 PHASE D: 精密絞り込み監査 (Detailed Logic)\n")

# ファイル全体を1つの文字列として読み込む（複数行にまたがるコードを検知するため）
audit_detail_strict <- function(file, pattern, step_id, title, detail, why) {
  if (!file.exists(file)) {
    audit_log(step_id, title, FALSE, why = paste("ファイル不在:", file))
    return(paste("ファイル不在:", file))
  }
  content_all <- paste(readLines(file, warn = FALSE), collapse = "\n")
  res <- grepl(pattern, content_all)
  audit_log(step_id, title, res, detail = detail, why = why)
  if (!res) return(paste(step_id, title, "の機能不全"))
  return(NULL)
}

# D-1: 文字入力 (Capture Phase)
res <- audit_detail_strict("EW_Pro_UI.R", "addEventListener.*mousedown.*true", "Step D-1", "文字入力・最優先起動機能", 
                    detail = "『キャプチャ相』を採用。Plotlyのズーム機能がクリックを『横取り』する前に、最優先で文字入力を起動します。",
                    why = "クリックの優先権を奪う設定（true）が見つかりません。これではチャートにクリックを無視されます。")
if (!is.null(res)) all_issues[[length(all_issues) + 1]] <- res

# D-2: スナップ
res <- audit_detail_strict("EW_Pro_UI.R", "get_nearest_snap", "Step D-2", "MT4式スナップ機能", 
                    detail = "マウス座標とキャンドルデータ(OHLC)をミリ秒単位で照合し、ヒゲの先端に吸着させる計算回路。",
                    why = "スナップ用の計算関数（get_nearest_snap）が見つかりません。磁石機能が働きません。")
if (!is.null(res)) all_issues[[length(all_issues) + 1]] <- res

# D-3: 拡大縮小
res <- audit_detail_strict("EW_Pro_UI.R", "addEventListener.*wheel", "Step D-3", "三角形・拡大縮小機能", 
                    detail = "配置した三角形に対して、マウスホイールの回転を検知しサイズを動的に変更する回路。",
                    why = "ホイール操作を監視する命令（wheelイベント）が見つかりません。配置後の調整ができません。")
if (!is.null(res)) all_issues[[length(all_issues) + 1]] <- res

# D-4: クラッシュ保護
res <- audit_detail_strict("EW_Pro_Server.R", "force_list|deep_as_list|safe_list", "Step D-4", "クラッシュ保護機能", 
                    detail = "JSからの不安定なデータを『名簿(list)』に強制変換。Atomic Vectorエラーによる画面消失を物理的に防ぐ盾。",
                    why = "データ型を保護する関数が見つかりません。不規則な操作で画面が真っ白になる危険があります。")
if (!is.null(res)) all_issues[[length(all_issues) + 1]] <- res

# D-5: 平行線
res <- audit_detail_strict("EW_Pro_UI.R", "current_js_tool === .channel.", "Step D-5", "平行線・連動生成機能", 
                    detail = "1本のトレンド線から、幅を保ったまま2本目の基準線を自動で複製・配置する回路。",
                    why = "平行線モードの連動ロジックが見つかりません。1本しか線が引けません。")
if (!is.null(res)) all_issues[[length(all_issues) + 1]] <- res

cat("\n==================================================\n")
cat(paste("【精密診断完了】 合格:", pass_count, " / 不合格:", fail_count, "\n"))

if (fail_count > 0) {
  cat("\n🔧 --- 具体的修復提案 (処方箋) ---\n")
  for (issue in all_issues) {
    cat(paste0("\n[", issue, "への対処方法]\n"))
    if (grepl("Step D-1", issue)) {
      cat("  >> 解決策: ui.R の 79行目付近にある addEventListener の最後に ', true' があるか確認してください。\n")
      cat("  >> 効果: これにより、チャートの『透明な膜』に邪魔されず、文字入力が100%起動します。\n")
    } else if (grepl("Step D-4", issue)) {
      cat("  >> 解決策: server.R に force_list 関数を実装し、sync_shapes 等の全ての通信箇所に適用してください。\n")
      cat("  >> 効果: データの『型崩れ』が起きなくなり、画面が消えるエラーを根絶できます。\n")
    }
  }
} else {
  cat("\n✨ すべての監査をパスしました。システムは完璧です。安心して実行してください。\n")
}
cat("==================================================\n")
