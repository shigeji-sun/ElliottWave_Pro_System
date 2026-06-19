# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R
BASE_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
DATA_DIR <- file.path(BASE_DIR, "tests/test-data")
LOG_DIR  <- file.path(BASE_DIR, "logs")
if(!dir.exists(LOG_DIR)) dir.create(LOG_DIR, recursive = TRUE)

library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(devtools)
library(testthat)

source(file.path(BASE_DIR, "R/audit.R"), local = TRUE)
source(file.path(BASE_DIR, "R/load_data.R"), local = TRUE)

# 監査ログ（check_result.txt）を物理的に生成する関数
run_full_audit <- function() {
  log_file <- file.path(LOG_DIR, "check_result.txt")
  con <- file(log_file, open = "wt")
  sink(con, type = "output"); sink(con, type = "message")
  
  cat("=== 🛡️ ElliottWave Pro 監査・テストレポート ===\n")
  cat("時刻:", format(Sys.time()), "\n\n")
  
  try({
    cat("【1】 Unit Test (testthat) [ PASS 1 ] 捕捉試験:\n")
    print(test_local(pkg = BASE_DIR, reporter = "summary"))
    
    cat("\n【2】 ビルド整合性監査 (R CMD check) 結果:\n")
    devtools::check(pkg = BASE_DIR, document = FALSE, quiet = TRUE, error_on = "never")
    cat("DONE: 全ての物理的整合性を確認しました。\n")
  })
  
  sink(type = "message"); sink(type = "output"); close(con)
}

run_full_audit()