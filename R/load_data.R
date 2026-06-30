# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# v8.93 [Pure Physics: Explicit Scoping & No Suppressors]

library(lubridate)
library(tidyr)
library(tools)
library(utils)

load_data <- function(file_path) {
  # 1. 物理ディレクトリとキャッシュパスの確定
  cache_dir <- "data_cache"
  if (!dir.exists(cache_dir)) dir.create(cache_dir)
  cache_path <- file.path(cache_dir, paste0(tools::file_path_sans_ext(basename(file_path)), ".rds"))
  
  # キャッシュの整合性確認
  if (file.exists(cache_path)) {
    if (file.info(cache_path)$mtime >= file.info(file_path)$mtime) return(readRDS(cache_path))
  }
  
  # 2. 物理的な読込とヘッダー正規化（だましなし）
  raw_df <- utils::read.csv(file_path, stringsAsFactors = FALSE, fileEncoding = "CP932")
  header_names <- tolower(names(raw_df))
  header_names[header_names %in% c("open", "始値")]  <- "Open"
  header_names[header_names %in% c("high", "高値")]  <- "High"
  header_names[header_names %in% c("low", "安値")]   <- "Low"
  header_names[header_names %in% c("close", "終値")] <- "Close"
  names(raw_df) <- header_names
  
  # 3. 日時パースと物理ソート（明示的指定）
  time_col <- names(raw_df)[1]
  raw_df$datetime_posix <- lubridate::parse_date_time(raw_df[[time_col]], orders = c("Ymd HMS", "Y/m/d H:M", "YmdHM"))
  
  df <- raw_df[!is.na(raw_df$datetime_posix), ]
  df <- df[!duplicated(df$datetime_posix), ]
  df <- df[order(df$datetime_posix), ]
  
  # 4. unit_sec の抽出（'by' エラーの物理根絶）
  diffs <- diff(df$datetime_posix)
  if (length(diffs) == 0) return(df)
  unit_counts <- table(diffs)
  unit_sec <- as.numeric(names(unit_counts)[which.max(unit_counts)])
  if (is.na(unit_sec) || unit_sec <= 0) unit_sec <- 60
  
  # 5. LOCF 補完論理の物理実装（merge による完全結合）
  full_ts <- seq(from = min(df$datetime_posix), to = max(df$datetime_posix), by = unit_sec)
  res_df <- data.frame(datetime_posix = full_ts)
  res_df <- merge(res_df, df, by = "datetime_posix", all.x = TRUE)
  
  # 補完フラグと価格の物理代入（df$列名 形式の徹底）
  res_df$is_filled <- is.na(res_df$Close)
  res_df <- tidyr::fill(res_df, "Close", .direction = "down")
  
  res_df$Open  <- ifelse(res_df$is_filled, res_df$Close, res_df$Open)
  res_df$High  <- ifelse(res_df$is_filled, res_df$Close, res_df$High)
  res_df$Low   <- ifelse(res_df$is_filled, res_df$Close, res_df$Low)
  
  # 適合証明の刻印
  attr(res_df, "certification") <- list(logic = "LOCF_V8.93", timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  saveRDS(res_df, cache_path)
  return(res_df)
}