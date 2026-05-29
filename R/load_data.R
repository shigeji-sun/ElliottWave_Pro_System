# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
library(dplyr)
library(lubridate)

load_data <- function(file_path) {
  start_time <- Sys.time()
  cache_hit <- FALSE
  safe_path <- gsub("\\\\", "/", file_path)
  cache_file <- paste0(safe_path, "_v9_utc_final.rds")
  
  if(file.exists(cache_file)) {
    df <- tryCatch({ readRDS(cache_file) }, error = function(e) { NULL })
    if(!is.null(df) && "datetime_posix" %in% names(df)) { cache_hit <- TRUE }
  }
  
  if(!cache_hit) {
    df <- tryCatch({
      read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="CP932")
    }, error = function(e) {
      read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="UTF-8")
    })
    
    # 日時パース (UTC固定)
    pure_date <- sub("T.*", "", as.character(df[[1]]))
    pure_time <- sub(".*T", "", as.character(df[[2]]))
    df$datetime_posix <- as.POSIXct(paste(pure_date, pure_time), format="%Y-%m-%d %H:%M:%S", tz="UTC")
    df$datetime <- format(df$datetime_posix, "%Y-%m-%d %H:%M:%S")
    
    # OHLCの数値化
    for(col in 3:6) df[[col]] <- as.numeric(gsub("[^0-9.]", "", as.character(df[[col]])))
    names(df)[3:6] <- c("Open", "High", "Low", "Close")
    
    df <- df %>% filter(!is.na(datetime_posix)) %>% arrange(datetime_posix) %>% distinct(datetime_posix, .keep_all=TRUE)
    saveRDS(df, cache_file)
  }
  
  attr(df, "cache_hit") <- cache_hit
  attr(df, "proc_time") <- round(as.numeric(difftime(Sys.time(), start_time, units="secs")), 3)
  return(df)
}