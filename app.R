library(shiny)
library(plotly)
library(ggplot2)
library(dplyr)
library(lubridate)

# ==============================================================================
# 1. 【超巨大データ対応】指定された期間だけを切り出すRDS読込
# ==============================================================================
load_candle_rds_by_range <- function(time_frame, start_date, end_date) {
  base_dir <- "C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/tests/test-data/"
  
  file_name <- sprintf("%s.csv.rds", time_frame)
  full_path <- file.path(base_dir, file_name)
  
  if (!file.exists(full_path)) return(NULL)
  
  df <- readRDS(full_path)
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  colnames(df) <- toupper(colnames(df))
  
  if ("DATE" %in= colnames(df)) {
    df$DATE <- as.Date(df$DATE)
    df <- df %>% filter(DATE >= as.Date(start_date) & DATE <= as.Date(end_date))
    # 時系列の間隔・順序を保証するため日付順にソート
    df <- df %>% arrange(DATE)
    df$DATE <- as.character(df$DATE)
  }
  
  return(df)
}

# ==============================================================================
# 2. 【本物のデバッグ機能】14個のファイルのデータ期間と健全性を動的に監査
# ==============================================================================
audit_rds_data_integrity <- function(base_dir) {
  target_files <- c(
    "10min.csv.rds", "10min.csv_v9_utc_final.rds", "1min.csv.rds",
    "1min.csv_v4_perfect_sync.rds", "1min.csv_v5_sorted_utc.rds",
    "1min.csv_v6_utc_final.rds", "1min.csv_v9_utc_final.rds",
    "20min.csv.rds", "30min.csv.rds", "3min.csv.rds",
    "5min.csv.rds", "5min.csv_v9_utc_final.rds",
    "60min.csv.rds", "60min.csv_v4_perfect_sync.rds"
  )
  
  audit_summary <- list()
  log_lines <- c("=== [DEBUG] ファイル選別＆データ整合性検査開始 ===")
  log_lines <- c(log_lines, sprintf("[💡確定] 対象フォルダから選別・ソート後のファイル数: %d 個をUIに反映します。", length(target_files)))
  
  for (f in target_files) {
    full_path := file.path(base_dir, f)
    
    if (!file.exists(full_path)) {
      log_lines <- c(log_lines, sprintf("[❌不具合] %s: 指定されたファイルがパスに存在しません", f))
      audit_summary[[f]] <- list(name = f, rows = 0, range = "データ無し", status = "ファイル無し")
      next
    }
    
    df <- tryCatch({ readRDS(full_path) }, error = function(e) { NULL })
    if (is.null(df)) {
      log_lines <- c(log_lines, sprintf("[❌エラー] %s: ファイル破損のためRDS読み込みに失敗しました", f))
      audit_summary[[f]] <- list(name = f, rows = 0, range = "読込不可", status = "破損検出")
      next
    }
    
    cols <- colnames(df)
    date_col <- cols[cols %in% c("Date", "date", "DATE", "日時")][1]
    
    data_range <- "不明"
    if (!is.na(date_col) && nrow(df) > 0) {
      dates <- as.Date(