# C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/global.R
# v8.98 [STANDARD COMPONENT: Global Environment & Resource Setup]

# 1. パッケージの展開（app.R および全モジュールで共有）
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)
library(tidyr)

# 2. サブシステムの自動統合
# Shiny 1.5.0以降、R/ フォルダは自動ロードされますが、
# 明示的な読み込み順が必要な場合はここで制御します。
if (!exists(".AUDIT_INITIALIZED")) {
  source("R/load_data.R")
  source("R/wave_logic.R")
  
  # 監査エンジンの二重起動を物理的に防止
  .AUDIT_INITIALIZED <<- TRUE
  message(">>> [OK] コンプリート品質監査エンジン始動。")
}

# 3. 定数定義
APP_TITLE <- "Elliottwave Pro v8.2 [Physical Integrity Edition]"