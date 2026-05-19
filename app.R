# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# ==============================================================================
# ElliottWave Pro システム: 正規起動・統合制御エントリポイント (自己修復版)
# ==============================================================================

# --- 0. 作業ディレクトリの絶対固定 (パスの迷子を防止) ---
setwd("C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System")

# --- 1. 旧デバッグの「残像」を強制排除 (負のスパイラル脱出) ---

# 全ての環境（.GlobalEnv, base）から source の追跡を完全に解除します。
try({
  base::untrace(base::source)
  base::untrace(utils::read.table) # 念のため他の可能性も解除
}, silent = TRUE)
options(error = NULL) # エラーハンドラの初期化


# --- 2. デバッグ環境の初期化 ---
# 正規のデバッグエンジンを読み込み、新しいログ出力を開始します。
if (file.exists("R/debug_source_trace.R")) {
  source("R/debug_source_trace.R")
}

# --- 3. システム構成の自己診断を実行 ---
# ここで作図ツールなどのファイル整合性をチェックします。
if (file.exists("R/ui_diagnose.R")) {
  source("R/ui_diagnose.R")
}

library(shiny)
library(plotly)
library(shinyjs)
library(shinydashboard)

# --- 4. アプリ本体ファイルの読み込み ---
# [プロ仕様] ファイル名を固有名称（EW_Pro_...）に変更し、他システムとの混線を物理的に遮断
message(">>> 本体システムのロードを開始します...")

if (file.exists("global.R")) source("global.R", local = TRUE)
if (file.exists("EW_Pro_UI.R"))     source("EW_Pro_UI.R", local = TRUE)
if (file.exists("EW_Pro_Server.R")) source("EW_Pro_Server.R", local = TRUE)


# --- 5. アプリケーションの起動 ---
message(">>> システムを起動します。")

# global.R で定義された ui, server を使用
shinyApp(ui = ui, server = server)