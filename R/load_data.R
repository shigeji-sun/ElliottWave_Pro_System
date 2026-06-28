# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# v8.58 [Data Integrity Engine: ASC Sort & LOCF Missing Fill]

library(dplyr)
library(lubridate)
library(tidyr)

load_data <- function(file_path) {
  # 1. 物理読込（エンコーディングは実態に合わせ CP932 を優先）
  raw_df <- read.csv(file_path, stringsAsFactors = FALSE, fileEncoding = "CP932")
  
  # 日時列のパース（複数の書式に対応する lubridate の柔軟なパースを採用）
  # 期待される列名: datetime または 日時（データ形式に合わせて調整）
  time_col <- if("datetime" %in% names(raw_df)) "datetime" else names(raw_df)[1]
  
  df <- raw_df %>%
    mutate(datetime_posix = parse_date_time(!!sym(time_col), orders = c("Ymd HMS", "Y/m/d H:M", "YmdHM"))) %>%
    filter(!is.na(datetime_posix))
  
  # 2. 物理的整合性：重複排除と昇順ソートの強制
  # 同一時刻がある場合は、データの並び順で後のものを採用（上書き）
  df <- df %>%
    distinct(datetime_posix, .keep_all = TRUE) %>%
    arrange(datetime_posix)
  
  # 3. 欠損検知：データの最小単位（インターバル）を動的に特定
  # 最頻値（mode）をそのデータの基本周期（1分、5分等）とみなす
  intervals <- diff(df$datetime_posix)
  unit_sec <- as.numeric(names(sort(table(intervals), decreasing = TRUE))[1])
  
  # 4. 前方穴埋め（LOCF）の実行
  # 開始時刻から終了時刻まで、unit_sec 刻みの完全な時間軸を生成
  full_ts <- seq(from = min(df$datetime_posix), to = max(df$datetime_posix), by = unit_sec)
  full_template <- data.frame(datetime_posix = full_ts)
  
  # 元データを完全時間軸に結合し、欠損箇所を特定
  res_df <- full_template %>%
    left_join(df, by = "datetime_posix") %>%
    mutate(is_filled = is.na(Close)) # 補完フラグ（監査ボード用）
  
  # LOCF論理式の実装: P(t) = P(t - dt)
  # 欠損したOHLCを、直前の Close（約定値）で埋める
  res_df <- res_df %>%
    fill(Close, .direction = "down") %>%
    mutate(
      Open  = ifelse(is_filled, Close, Open),
      High  = ifelse(is_filled, Close, High),
      Low   = ifelse(is_filled, Close, Low),
      Volume = ifelse(is_filled, 0, Volume) # 取引なしなのでVolumeは0
    )
  
  # 5. 監査用メタデータの付与
  attr(res_df, "audit_log") <- list(
    raw_rows = nrow(raw_df),
    valid_rows = nrow(df),
    filled_rows = sum(res_df$is_filled),
    unit_sec = unit_sec,
    anomalies = raw_df[raw_df$High < raw_df$Low, ] # 物理的異常値（H<L）の捕捉
  )
  
  return(res_df)
}