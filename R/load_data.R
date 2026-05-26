# R/load_data.R (日時統一・堅牢読込版)
library(dplyr)
library(lubridate)

load_data <- function(file_path) {
  start_time <- Sys.time()
  cache_hit <- FALSE
  
  safe_path <- gsub("\\\\", "/", file_path)
  cache_file <- paste0(safe_path, ".rds")
  
  # キャッシュチェック
  if(file.exists(cache_file)) {
    df_temp <- tryCatch({ readRDS(cache_file) }, error = function(e) { NULL })
    if(!is.null(df_temp) && "datetime_posix" %in% names(df_temp)) {
      df <- df_temp
      cache_hit <- TRUE
    }
  }
  
  if(!cache_hit) {
    df <- tryCatch({
      read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="CP932")
    }, error = function(e) {
      tryCatch({
        read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="UTF-8-BOM")
      }, error = function(e2) {
        read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="UTF-8")
      })
    })
    
    if(nrow(df) == 0) stop("データが空です: ", basename(file_path))

    pure_date <- sub("T.*", "", as.character(df[[1]]))
    pure_time <- sub(".*T", "", as.character(df[[2]]))
    pure_time <- sub("Z", "", pure_time)
    
    df$datetime_posix <- as.POSIXct(paste(pure_date, pure_time), format="%Y-%m-%d %H:%M:%S", tz="UTC")
    
    df[[1]] <- pure_date
    df[[2]] <- pure_time
    df$datetime <- format(df$datetime_posix, "%Y-%m-%d %H:%M:%S")
    
    for(col in 3:6) df[[col]] <- as.numeric(gsub("[^0-9.]", "", as.character(df[[col]])))
    names(df)[3:6] <- c("Open", "High", "Low", "Close")
    
    saveRDS(df, cache_file)
  }
  
  attr(df, "cache_hit") <- cache_hit
  attr(df, "proc_time") <- round(as.numeric(difftime(Sys.time(), start_time, units="secs")), 3)
  return(as.data.frame(df))
}
