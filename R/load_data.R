# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# ==============================================================================
# データ読み込みエンジン: 日本語列名・BOM・1899年異常値の完全修復版
# ==============================================================================
library(dplyr)
library(lubridate)

load_data <- function(file_path) {
  # BOM（見えない文字）を考慮して読み込み
  df <- read.csv(file_path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM")
  if (ncol(df) < 2) df <- read.csv(file_path, stringsAsFactors = FALSE, check.names = FALSE)
  
  # 【列名の物理変換】 日本語名をシステム用の英語名に強制置換
  # 全てのパターン（日本語・英語・BOM付き）を網羅します
  names(df) <- gsub("日付|Date|.*日付.*", "date", names(df))
  names(df) <- gsub("時間|Time|.*時間.*", "time", names(df))
  names(df) <- gsub("始値|Open|.*始値.*", "Open", names(df))
  names(df) <- gsub("高値|High|.*高値.*", "High", names(df))
  names(df) <- gsub("安値|Low|.*安値.*", "Low", names(df))
  names(df) <- gsub("終値|Close|.*終値.*", "Close", names(df))
  
  # 【物理修復】1899年などの異常値をカットし、日付と時間を正しく再合成
  # .data$ を使うことで、関数名（date）との衝突を完全に回避します
  df <- df %>%
    mutate(
      clean_date = gsub("T.*", "", .data$date),
      clean_time = ifelse(grepl("T", .data$time), gsub(".*T|Z", "", .data$time), .data$time),
      datetime_str = paste(clean_date, clean_time),
      datetime_posix = as.POSIXct(datetime_str, format="%Y-%m-%d %H:%M:%S", tz="Asia/Tokyo")
    )
  
  # 数値への強制変換（ここで「0列ですが...」エラーを根絶します）
  df$Open <- as.numeric(df$Open)
  df$High <- as.numeric(df$High)
  df$Low <- as.numeric(df$Low)
  df$Close <- as.numeric(df$Close)
  
  # 正常なデータのみを返す
  return(df %>% filter(!is.na(datetime_posix)))
}