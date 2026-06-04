# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R

# ==============================================================================
# 【第4層：事故記録（Record Audit）】事故の足跡を自動キャプチャ
# ==============================================================================
options(error = function() {
  log_file <- "ERROR_TRACEBACK.txt"
  err_msg <- geterrmessage()
  stack <- capture.output(traceback(10))
  writeLines(c("【第4層：事故記録】", paste("時刻:", Sys.time()), err_msg, stack), log_file)
})

suppressPackageStartupMessages({
  library(shiny); library(plotly); library(dplyr); library(lubridate); library(TTR); library(shinycssloaders); library(DT)
})

cat("\n##################################################\n")
cat("🚀 ElliottWave Pro v8.0：多重防御・統合監査マップ\n")
cat("##################################################\n\n")

# ==============================================================================
# 【第1層：基盤監査（Base Audit）】物理環境の点検
# ==============================================================================
cat("【第1層：基盤監査】 実行中...\n")
cat("  ├── 🌲 システム階層確認...")
results_tree <- length(list.files(".", recursive = FALSE)) > 0
cat(ifelse(results_tree, " [OK]\n", " [NG]\n"))

cat("  └── 💎 必須ライブラリ監査...")
source("R/load_data.R"); source("R/wave_logic.R"); source("R/audit.R")
cat(" [OK]\n")

# ==============================================================================
# 【第2層：論理監査（Logic Audit）】計算ロジックの存在証明
# 目的：メモリ上に波動計算ロジックが正しく展開されているかを確認
# ==============================================================================
cat("\n【第2層：論理監査】 実行中...\n")
cat("  ├── 🧠 波動判定エンジン(calculate_elliott_labels)...")
logic_check <- exists("calculate_elliott_labels")
cat(ifelse(logic_check, " [OK]\n", " [NG] 関数が見つかりません\n"))

cat("  └── 📈 データ供給エンジン(load_data)...")
data_engine_check <- exists("load_data")
cat(ifelse(data_engine_check, " [OK]\n", " [NG] 関数が見つかりません\n"))

if (results_tree && logic_check && data_engine_check) {
  cat("\n>>> ✅ 【第1層・第2層 合格】 基盤と論理の健全性を確認。テイクオフ！\n\n")
} else {
  cat("\n>>> ❌ 【警告】 システムのどこかに物理的・論理的不備があります。\n\n")
}