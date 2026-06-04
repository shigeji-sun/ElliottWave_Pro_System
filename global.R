# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R

# ==============================================================================
# ElliottWave Pro System v8.0：多重防御・統合監査マップ
# ==============================================================================
# (定義コメント...)

# 🛑 【第4層：ノイズ根絶】抽象的なTracingメッセージを物理的に停止
try(base::untrace(base::source), silent = TRUE)

# 【第4層：事故記録】の配線
options(error = function() {
  log_file <- "ERROR_TRACEBACK.txt"
  err_msg <- geterrmessage()
  stack <- capture.output(traceback(10))
  writeLines(c("【第4層：事故記録】", paste("時刻:", Sys.time()), err_msg, stack), log_file)
})

suppressPackageStartupMessages({
  library(shiny); library(plotly); library(dplyr); library(lubridate); library(TTR); library(shinycssloaders); library(DT)
})

# CSV選択肢の事前生成（app.Rで使用）
csv_files <- list.files(pattern="\\.csv$", recursive=TRUE)
csv_files <- csv_files[!grepl("(_archives_legacy|agent-core|logs|config)", csv_files)]
csv_choices <- if(length(csv_files) > 0) setNames(csv_files, basename(csv_files)) else c("なし" = "")

cat("\n##################################################\n")
cat("🚀 ElliottWave Pro v8.0：多重防御・統合監査マップ\n")
cat("##################################################\n\n")

# --- 【第1層：基盤監査】 ---
cat("【第1層：基盤監査 (Base Audit)】\n")
cat("  ├── 🌲 [1.1] 物理ファイル確認...")
source("R/load_data.R", local = FALSE); source("R/wave_logic.R", local = FALSE); source("R/audit.R", local = FALSE)
cat(" [OK]\n")

# --- 【第2層：論理監査】 ---
cat("\n【第2層：論理監査 (Logic Audit)】\n")
check_func <- function(name) { exists(name) && is.function(get(name)) }
funcs <- c("load_data", "calculate_elliott_labels", "EW_Pro_AuditUI", "EW_Pro_AuditServer")
for(f in funcs) {
  status <- if(check_func(f)) "✅ 稼働可能" else "❌ 欠損"
  cat(sprintf("  ├── 🧠 [%s] : %s\n", f, status))
}

if (all(sapply(funcs, check_func))) {
  cat("\n>>> ✅ 【第1層・第2層 合格】 健全性を確認。テイクオフ！\n\n")
}