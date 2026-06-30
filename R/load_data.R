# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# v8.98 [Professional Data Engine: Universal Header & LOCF Integrity]

library(dplyr); library(lubridate); library(tidyr); library(tools); library(utils)

load_data <- function(file_path) {
  cache_dir <- "data_cache"; if (!dir.exists(cache_dir)) dir.create(cache_dir)
  cache_path <- file.path(cache_dir, paste0(tools::file_path_sans_ext(basename(file_path)), ".rds"))
  
  if (file.exists(cache_path) && file.info(cache_path)$mtime >= file.info(file_path)$mtime) return(readRDS(cache_path))
  
  # 1. 物理読込（文字コード自動判別）
  raw_df <- tryCatch(
    utils::read.csv(file_path, stringsAsFactors = FALSE, fileEncoding = "CP932"),
    error = function(e) utils::read.csv(file_path, stringsAsFactors = FALSE)
  )
  if (nrow(raw_df) == 0) return(NULL)
  
  # 2. 汎用ヘッダー正規化（適合性と汎用性の両立）
  orig_names <- names(raw_df)
  norm_names <- tolower(orig_names)
  map <- c(Open="open|始値", High="high|高値", Low="low|安値", Close="close|終値", Volume="volume|出来高")
  for(target in names(map)) {
    match_idx <- grep(map[target], norm_names)
    if(length(match_idx) > 0) names(raw_df)[match_idx[1]] <- target
  }
  
  # 3. 物理ソート ＆ 重複排除
  time_col <- if("datetime" %in% names(raw_df)) "datetime" else names(raw_df)[1]
  df <- raw_df %>%
    dplyr::mutate(datetime_posix = lubridate::parse_date_time(!!dplyr::sym(time_col), orders = c("Ymd HMS", "Y/m/d H:M", "YmdHM"))) %>%
    dplyr::filter(!is.na(datetime_posix)) %>% 
    dplyr::distinct(datetime_posix, .keep_all = TRUE) %>% 
    dplyr::arrange(datetime_posix)
  
  # 4. unit_sec の精密抽出（'by' エラーを物理的に根絶）
  diffs <- diff(df$datetime_posix)
  if (length(diffs) == 0) return(df)
  u_table <- table(diffs)
  unit_sec <- as.numeric(names(u_table)[which.max(u_table)])
  if (is.na(unit_sec) || unit_sec <= 0) unit_sec <- 60
  
  # 5. LOCF 物理補完（完全時間軸の生成）
  full_ts <- seq(from = min(df$datetime_posix), to = max(df$datetime_posix), by = unit_sec)
  res_df <- data.frame(datetime_posix = full_ts) %>%
    dplyr::left_join(df, by = "datetime_posix") %>%
    dplyr::mutate(is_filled = is.na(Close)) %>%
    tidyr::fill(Close, .direction = "down") %>%
    dplyr::mutate(Open = ifelse(is_filled, Close, Open), High = ifelse(is_filled, Close, High), Low = ifelse(is_filled, Close, Low))
  
  attr(res_df, "certification") <- list(logic = "LOCF_V8.98", timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  saveRDS(res_df, cache_path); return(res_df)
}# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# v8.98 [Professional Data Engine: Universal Header & LOCF Integrity]

library(dplyr); library(lubridate); library(tidyr); library(tools); library(utils)

load_data <- function(file_path) {
  cache_dir <- "data_cache"; if (!dir.exists(cache_dir)) dir.create(cache_dir)
  cache_path <- file.path(cache_dir, paste0(tools::file_path_sans_ext(basename(file_path)), ".rds"))
  
  if (file.exists(cache_path) && file.info(cache_path)$mtime >= file.info(file_path)$mtime) return(readRDS(cache_path))
  
  # 1. 物理読込（文字コード自動判別）
  raw_df <- tryCatch(
    utils::read.csv(file_path, stringsAsFactors = FALSE, fileEncoding = "CP932"),
    error = function(e) utils::read.csv(file_path, stringsAsFactors = FALSE)
  )
  if (nrow(raw_df) == 0) return(NULL)
  
  # 2. 汎用ヘッダー正規化（適合性と汎用性の両立）
  orig_names <- names(raw_df)
  norm_names <- tolower(orig_names)
  map <- c(Open="open|始値", High="high|高値", Low="low|安値", Close="close|終値", Volume="volume|出来高")
  for(target in names(map)) {
    match_idx <- grep(map[target], norm_names)
    if(length(match_idx) > 0) names(raw_df)[match_idx[1]] <- target
  }
  
  # 3. 物理ソート ＆ 重複排除
  time_col <- if("datetime" %in% names(raw_df)) "datetime" else names(raw_df)[1]
  df <- raw_df %>%
    dplyr::mutate(datetime_posix = lubridate::parse_date_time(!!dplyr::sym(time_col), orders = c("Ymd HMS", "Y/m/d H:M", "YmdHM"))) %>%
    dplyr::filter(!is.na(datetime_posix)) %>% 
    dplyr::distinct(datetime_posix, .keep_all = TRUE) %>% 
    dplyr::arrange(datetime_posix)
  
  # 4. unit_sec の精密抽出（'by' エラーを物理的に根絶）
  diffs <- diff(df$datetime_posix)
  if (length(diffs) == 0) return(df)
  u_table <- table(diffs)
  unit_sec <- as.numeric(names(u_table)[which.max(u_table)])
  if (is.na(unit_sec) || unit_sec <= 0) unit_sec <- 60
  
  # 5. LOCF 物理補完（完全時間軸の生成）
  full_ts <- seq(from = min(df$datetime_posix), to = max(df$datetime_posix), by = unit_sec)
  res_df <- data.frame(datetime_posix = full_ts) %>%
    dplyr::left_join(df, by = "datetime_posix") %>%
    dplyr::mutate(is_filled = is.na(Close)) %>%
    tidyr::fill(Close, .direction = "down") %>%
    dplyr::mutate(Open = ifelse(is_filled, Close, Open), High = ifelse(is_filled, Close, High), Low = ifelse(is_filled, Close, Low))
  
  attr(res_df, "certification") <- list(logic = "LOCF_V8.98", timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  saveRDS(res_df, cache_path); return(res_df)
}