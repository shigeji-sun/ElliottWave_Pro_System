# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# v8.84 [Final Physical Engine: Strict LOCF & RDS Persistence]

library(dplyr)
library(lubridate)
library(tidyr)
library(tools)

load_data <- function(file_path) {
  # --- [1] 保存先(data_cache)の確保とパス生成 ---
  cache_dir <- "data_cache"
  if (!dir.exists(cache_dir)) dir.create(cache_dir)
  base_name <- tools::file_path_sans_ext(basename(file_path))
  cache_path <- file.path(cache_dir, paste0(base_name, ".rds"))
  
  # キャッシュがソースより新しい場合は即ロード
  if (file.exists(cache_path)) {
    if (file.info(cache_path)$mtime >= file.info(file_path)$mtime) return(readRDS(cache_path))
  }
  
  # --- [2] 物理読込とソート (物理的昇順の確定) ---
  raw_df <- tryCatch(
    read.csv(file_path, stringsAsFactors = FALSE, fileEncoding = "CP932"),
    error = function(e) read.csv(file_path, stringsAsFactors = FALSE)
  )
  time_col <- if("datetime" %in% names(raw_df)) "datetime" else names(raw_df)[1]
  
  df <- raw_df %>%
    mutate(datetime_posix = parse_date_time(!!sym(time_col), orders = c("Ymd HMS", "Y/m/d H:M", "YmdHM"))) %>%
    filter(!is.na(datetime_posix)) %>% 
    distinct(datetime_posix, .keep_all = TRUE) %>% 
    arrange(datetime_posix)
  
  # [3] 最小単位(秒)の抽出
  unit_sec <- as.numeric(names(sort(table(diff(df$datetime_posix)), decreasing = TRUE))[1])
  
  # --- [4] 前方穴埋め（LOCF）の実行 (# 指示済みの物理論理を厳格適用) ---
  # 開始時刻から終了時刻まで、unit_sec 刻みの完全な時間軸を生成
  full_ts <- seq(from = min(df$datetime_posix), to = max(df$datetime_posix), by = unit_sec)
  full_template <- data.frame(datetime_posix = full_ts)
  
  # 元データを完全時間軸に結合し、欠損箇所を特定
  res_df <- full_template %>%
    left_join(df, by = "datetime_posix") %>%
    mutate(is_filled = is.na(Close)) # 補完フラグ（監査ボード用）
  
  # LOCF論理式の実装: P(t) = P(t - dt)
  res_df <- res_df %>%
    fill(Close, .direction = "down") %>%
    mutate(
      Open  = ifelse(is_filled, Close, Open),
      High  = ifelse(is_filled, Close, High),
      Low   = ifelse(is_filled, Close, Low),
      Volume = ifelse(is_filled, 0, Volume)
    )
  
  # 適合証明(Certification)の刻印
  attr(res_df, "certification") <- list(
    logic = "LOCF_V8.84",
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )
  
  # 永続化保存
  saveRDS(res_df, cache_path)
  return(res_df)
}