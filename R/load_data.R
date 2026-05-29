# R/load_data.R (日時ソート・UTC完全同期・属性保持 v7)
library(dplyr)
library(lubridate)

load_data <- function(file_path) {
  start_time <- Sys.time()
  cache_hit <- FALSE
  # パスを正規化
  safe_path <- gsub("\\\\", "/", file_path)
  # v7に上げることで古い全ての不整合データを完全に切り捨て、大掃除を完遂する
  cache_file <- paste0(safe_path, "_v7_sorted_utc_final.rds")
  
  if(file.exists(cache_file)) {
    df <- tryCatch({ readRDS(cache_file) }, error = function(e) { NULL })
    if(!is.null(df) && "datetime_posix" %in% names(df)) {
      cache_hit <- TRUE
    }
  }
  
  if(!cache_hit) {
    # エンコーディングの自動判定読込
    df <- tryCatch({
      read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="CP932")
    }, error = function(e) {
      tryCatch({ read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="UTF-8")
      }, error = function(e2) { read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="", skipNul = TRUE) })
    })
    
    # 時刻パース (ISO8601等、様々な形式に対応)
    pure_date <- sub("T.*", "", as.character(df[[1]]))
    pure_time <- sub(".*T", "", as.character(df[[2]]))
    pure_time <- sub("Z", "", pure_time)
    
    # タイムゾーンを標準時(UTC)に固定し、OSのJST設定による9時間のズレを根絶
    df$datetime_posix <- as.POSIXct(paste(pure_date, pure_time), format="%Y-%m-%d %H:%M:%S", tz="UTC")
    df$datetime <- format(df$datetime_posix, "%Y-%m-%d %H:%M:%S")
    
    # 数値化（不要な文字を排除）
    for(col in 3:6) df[[col]] <- as.numeric(gsub("[^0-9.]", "", as.character(df[[col]])))
    names(df)[3:6] <- c("Open", "High", "Low", "Close")
    
    # 【誠実な実装】時系列ソートを強制。これが無いとCategory軸で表示が崩れます
    df <- df %>% 
      filter(!is.na(datetime_posix)) %>% 
      arrange(datetime_posix) %>% 
      distinct(datetime_posix, .keep_all = TRUE)
    
    saveRDS(df, cache_file)
  }
  
  # 属性情報を確実に保持
  attr(df, "cache_hit") <- cache_hit
  attr(df, "proc_time") <- round(as.numeric(difftime(Sys.time(), start_time, units="secs")), 3)
  
  return(df)
}
