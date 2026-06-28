# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# v8.72 [Strict Restoration: Full LOCF & 1mini.rds]

library(dplyr)
library(lubridate)
library(tidyr)
library(tools)

load_data <- function(file_path) {
  cache_dir <- "data_cache"
  if (!dir.exists(cache_dir)) dir.create(cache_dir)
  base_name <- tools::file_path_sans_ext(basename(file_path))
  cache_path <- file.path(cache_dir, paste0(base_name, ".rds"))
  
  if (file.exists(cache_path)) {
    csv_info <- file.info(file_path); rds_info <- file.info(cache_path)
    if (rds_info$mtime >= csv_info$mtime) return(readRDS(cache_path))
  }
  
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
  
  intervals <- diff(df$datetime_posix)
  unit_sec <- as.numeric(names(sort(table(intervals), decreasing = TRUE))[1])
  
  # --- [4. 前方穴埋め（LOCF）の実行] (v8.58 承認論理) ---
  full_ts <- seq(from = min(df$datetime_posix), to = max(df$datetime_posix), by = unit_sec)
  full_template <- data.frame(datetime_posix = full_ts)
  
  res_df <- full_template %>%
    left_join(df, by = "datetime_posix") %>%
    mutate(is_filled = is.na(Close))
  
  res_df <- res_df %>%
    fill(Close, .direction = "down") %>%
    mutate(
      Open  = ifelse(is_filled, Close, Open),
      High  = ifelse(is_filled, Close, High),
      Low   = ifelse(is_filled, Close, Low),
      Volume = ifelse(is_filled, 0, Volume)
    )
  
  attr(res_df, "certification") <- list(logic = "LOCF_V8.72_STRICT", timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  saveRDS(res_df, cache_path)
  return(res_df)
}