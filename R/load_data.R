# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# ==============================================================================
# データ読み込みエンジン: 位置ベース列名特定 & 1899年異常値修復
# ==============================================================================
library(dplyr)
library(lubridate)

load_data <- function(file_path) {
  # 1. 読み込み (BOM付きUTF-8を試行、ダメならデフォルト)
  df <- tryCatch({
    read.csv(file_path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM")
  }, error = function(e) {
    read.csv(file_path, stringsAsFactors = FALSE, check.names = FALSE)
  })
  
  # 2. 列名の強制割当 (位置ベース: 日本語・BOM・引用符の影響を完全に排除)
  # 期待される順序: [1]日付 [2]時間 [3]始値 [4]高値 [5]安値 [6]終値
  if (ncol(df) >= 6) {
    names(df)[1:6] <- c("date", "time", "Open", "High", "Low", "Close")
  } else {
    # 列が不足している場合の緊急キーワード置換
    names(df) <- gsub(".*日付.*|.*Date.*", "date", names(df), ignore.case = TRUE)
    names(df) <- gsub(".*時間.*|.*Time.*", "time", names(df), ignore.case = TRUE)
    names(df) <- gsub(".*始値.*|.*Open.*", "Open", names(df), ignore.case = TRUE)
    names(df) <- gsub(".*高値.*|.*High.*", "High", names(df), ignore.case = TRUE)
    names(df) <- gsub(".*安値.*|.*Low.*", "Low", names(df), ignore.case = TRUE)
    names(df) <- gsub(".*終値.*|.*Close.*", "Close", names(df), ignore.case = TRUE)
  }
  
  # date列が存在するか最終確認（失敗時は検出された列名を報告して停止）
  if (!"date" %in% names(df)) {
    stop(paste("列特定失敗。検出列:", paste(names(df), collapse=", ")))
  }
  
  # 3. 物理修復: 1899年異常値の除去とPOSIX日時への合成
  # .data[[]] を使用して関数名（date）との衝突を鉄壁ガードします
  df <- df %>%
    mutate(
      clean_date = gsub("T.*", "", as.character(.data[["date"]])),
      clean_time = ifelse(grepl("T", as.character(.data[["time"]])), 
                          gsub(".*T|Z", "", as.character(.data[["time"]])), 
                          as.character(.data[["time"]])),
      datetime_str = paste(clean_date, clean_time),
      datetime_posix = as.POSIXct(datetime_str, format="%Y-%m-%d %H:%M:%S", tz="Asia/Tokyo")
    )
  
  # 数値型へ強制変換（文字列混入による描画エラーを防止）
  df$Open  <- as.numeric(df$Open)
  df$High  <- as.numeric(df$High)
  df$Low   <- as.numeric(df$Low)
  df$Close <- as.numeric(df$Close)
  
  # 有効な日時データのみを返却
  return(df %>% filter(!is.na(datetime_posix)))
}