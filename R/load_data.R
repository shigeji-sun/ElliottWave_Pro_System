# C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/R/load_data.R
# v8.98 [RESTORED: Precision ISO8601 String Slicer]

library(dplyr); library(lubridate); library(tidyr); library(utils)

load_data <- function(file_path) {
  if (!file.exists(file_path)) return(NULL)
  
  # 物理読込 (UTF-8)
  raw_df <- tryCatch(
    utils::read.csv(file_path, stringsAsFactors=FALSE, fileEncoding="UTF-8"),
    error = function(e) utils::read.csv(file_path, stringsAsFactors=FALSE)
  )
  
  if (nrow(raw_df) == 0) return(NULL)
  
  # 列名強制マッピング
  if (ncol(raw_df) >= 6) {
    names(raw_df)[1:6] <- c("D_Raw", "T_Raw", "open", "High", "Low", "close")
  }
  
  # 日時修復ロジック：ISO8601 (2021-01-04T00:00:00Z) の文字位置を固定して抽出
  df <- raw_df %>%
    dplyr::mutate(
      # 日付列から先頭10文字 (YYYY-MM-DD) を抽出
      d_str = substr(as.character(D_Raw), 1, 10),
      # 時間列 (1899-12-31T16:30:00Z) の12文字目から8文字分 (HH:MM:SS) を抽出
      t_str = substr(as.character(T_Raw), 12, 19),
      # 両者を結合してPOSIXctに変換
      datetime_posix = lubridate::ymd_hms(paste(d_str, t_str))
    ) %>% 
    dplyr::filter(!is.na(datetime_posix)) %>% 
    dplyr::distinct(datetime_posix, .keep_all=TRUE) %>% 
    dplyr::arrange(datetime_posix)
  
  # 物理補完 (LOCF)
  diffs <- diff(df$datetime_posix)
  if (length(diffs) > 0) {
    unit_sec <- as.numeric(names(table(diffs))[which.max(table(diffs))])
    full_ts <- seq(from=min(df$datetime_posix), to=max(df$datetime_posix), by=unit_sec)
    df <- data.frame(datetime_posix=full_ts) %>%
      dplyr::left_join(df, by="datetime_posix") %>%
      tidyr::fill(close, open, High, Low, .direction="down")
  }
  
  return(df)
}