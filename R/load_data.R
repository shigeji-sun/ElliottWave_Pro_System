# R/load_data.R (高速キャッシュ・直結モデル)
# ==========================================================
# [鉄則1] 上位足への計算は一切行わない (読み込みのみ)
# [鉄則2] 二回目以降は .rds から瞬時に引き出す
# ==========================================================
library(dplyr)
library(lubridate)

load_data <- function(file_path) {
  start_time <- Sys.time()
  cache_hit <- FALSE
  
  # 1. パスの正規化
  safe_path <- gsub("\\\\", "/", file_path)
  
  # 2. キャッシュの検索
  # フォルダの指定なしで、同じ場所に .rds を作成して管理
  cache_file <- paste0(safe_path, ".rds")
  
  if(file.exists(cache_file)) {
    # 🚀 キャッシュがあれば、計算せず瞬時に引き出す
    df <- readRDS(cache_file)
    cache_hit <- TRUE
  } else {
    # ⚠️ 初回のみ CSV から読み込み (ISO8601対応)
    df <- tryCatch({
      read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="UTF-8")
    }, error = function(e) {
      read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="CP932")
    })
    
    # 最小限の整理 (日時合体と数値化のみ、集計はしない)
    pure_date <- sub("T.*", "", as.character(df[[1]]))
    pure_time <- sub(".*T", "", as.character(df[[2]]))
    pure_time <- sub("Z", "", pure_time)
    df$datetime <- as.POSIXct(paste(pure_date, pure_time), format="%Y-%m-%d %H:%M:%S", tz="UTC")
    
    for(col in 3:6) df[[col]] <- as.numeric(gsub("[^0-9.]", "", as.character(df[[col]])))
    names(df)[3:6] <- c("Open", "High", "Low", "Close")
    
    # 💾 変換したデータを RDS として保存 (次からはこれを使う)
    saveRDS(df, cache_file)
  }
  
  # 監査用データの付与
  attr(df, "cache_hit") <- cache_hit
  attr(df, "proc_time") <- round(as.numeric(difftime(Sys.time(), start_time, units="secs")), 3)
  return(as.data.frame(df))
}
