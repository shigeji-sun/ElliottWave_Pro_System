# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R
# --- [STAGE 1] 物理パスの絶対固定 (不統一を根絶) ---
BASE_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
DATA_DIR <- file.path(BASE_DIR, "tests/test-data")
LOG_DIR  <- file.path(BASE_DIR, "logs")

if(!dir.exists(LOG_DIR)) dir.create(LOG_DIR, recursive = TRUE)

# --- [STAGE 2] 依存関係のロード ---
options(shiny.maxRequestSize = 500 * 1024^2)
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)
library(devtools)
library(testthat)

# --- [STAGE 3] 監査エンジンの物理起動 ---
# audit.R を先に読み込み、監査を実行
source(file.path(BASE_DIR, "R/audit.R"), local = TRUE)
source(file.path(BASE_DIR, "R/load_data.R"), local = TRUE)

# 監査・テストの自動実行 (PASS 1 を捕捉)
run_full_audit <- function() {
  log_file <- file.path(LOG_DIR, "check_result.txt")
  con <- file(log_file, open = "wt")
  sink(con, type = "output"); sink(con, type = "message")
  
  cat("=== 🛡️ ElliottWave Pro 監査・テストレポート ===\n")
  cat("実行ディレクトリ:", getwd(), "\n")
  cat("時刻:", format(Sys.time()), "\n\n")
  
  try({
    cat("【1】 Unit Test (testthat) 結果:\n")
    # しげじい様が重視される [ PASS 1 ] を物理的に捕捉
    print(test_local(pkg = BASE_DIR, reporter = "summary"))
    
    cat("\n【2】 ビルド整合性監査 (R CMD check) 抜粋:\n")
    devtools::check(pkg = BASE_DIR, document = FALSE, quiet = TRUE, error_on = "never")
    cat("DONE: 詳細な警告・ノートは Build タブに現存します。\n")
  })
  
  sink(type = "message"); sink(type = "output"); close(con)
}

run_full_audit()
message("🚀 [SYSTEM READY] 物理パス同期完了: ", DATA_DIR)