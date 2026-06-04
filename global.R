# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R

# ==============================================================================
# ElliottWave Pro System v8.0：多重防御・統合監査マップ
# ==============================================================================
# 【第1層：基盤監査 (Base Audit)】 - 【物理的環境】
#    R本体、ライブラリ、ファイルの「器」があるかを確認。
# 【第2層：論理監査 (Logic Audit)】 - 【脳（ロジック）の健全性】
#    ZigZagやエリオット計算式が「正しくロードされ、使える状態か」を確認。
# 【第3層：供給監査 (Supply Audit)】 - 【燃料（データ）の検品】
#    CSVを五段階関門で精査。
# 【第4層：事故記録 (Record Audit)】 - 【ブラックボックス】
#    事故の瞬間の足跡（Traceback）を保存・展示。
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

# --- 【第1層：基盤監査】 ---
cat("【第1層：基盤監査 (Base Audit)】\n")
cat("  ├── 🌲 [1.1] 物理ファイル確認...")
source("R/load_data.R"); source("R/wave_logic.R"); source("R/audit.R")
cat(" [OK]\n")

# --- 【第2層：論理監査】 ---
cat("\n【第2層：論理監査 (Logic Audit)】\n")
# 抽象的な[OK]ではなく、関数の存在を物理的に一つずつ証明する
check_func <- function(name) {
  exists(name) && is.function(get(name))
}

funcs <- c("load_data", "calculate_elliott_labels", "EW_Pro_AuditUI", "EW_Pro_AuditServer")
for(f in funcs) {
  status <- if(check_func(f)) "✅ 稼働可能" else "❌ 欠損：ロード失敗"
  cat(sprintf("  ├── 🧠 [%s] : %s\n", f, status))
}

if (all(sapply(funcs, check_func))) {
  cat("\n>>> ✅ 全ての部品が揃いました。システムを起動します。\n\n")
} else {
  cat("\n>>> ❌ 【重大な欠損】 ロジックの一部が読み込めていません。起動を中止します。\n\n")
  stop("論理監査不合格。")
}