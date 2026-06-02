# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R

load_data <- function(file_path) {
  safe_path <- gsub("\\\\", "/", file_path)
  
  # 【重要】フォルダ（ディレクトリ）を指定された場合はエラーにせず中断する
  if (dir.exists(safe_path)) {
    message("⚠️ これはファイルではなくフォルダです: ", safe_path)
    return(NULL)
  }
  
  if (!file.exists(safe_path)) return(NULL)
  
  start_time <- Sys.time()
  cache_file <- paste0(safe_path, "_v9_utc_final.rds")
  
  if(file.exists(cache_file)) {
    df <- tryCatch({ readRDS(cache_file) }, error = function(e) { NULL })
    if(!is.null(df)) return(df)
  }
  
  df <- tryCatch({
    read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="CP932")
  }, error = function(e) {
    read.csv(safe_path, stringsAsFactors=F, check.names=F, fileEncoding="UTF-8")
  })
  
  # 列数チェック
  if (is.null(df) || ncol(df) < 2) return(NULL)
  
  # 日時変換
  tryCatch({
    pure_date <- sub("T.*", "", as.character(df[[1]]))
    pure_time <- sub(".*T", "", as.character(df[[2]]))
    df$datetime_posix <- as.POSIXct(paste(pure_date, pure_time), format="%Y-%m-%d %H:%M:%S", tz="UTC")
    df$datetime <- format(df$datetime_posix, "%Y-%m-%d %H:%M:%S")
  }, error = function(e) { return(NULL) })
  
  # OHLC数値化
  for(col in 3:min(6, ncol(df))) df[[col]] <- as.numeric(gsub("[^0-9.]", "", as.character(df[[col]])))
  names(df)[3:min(6, ncol(df))] <- c("Open", "High", "Low", "Close")[1:(min(6, ncol(df))-2)]
  
  df <- df %>% filter(!is.na(datetime_posix)) %>% arrange(datetime_posix)
  if(nrow(df) > 0) saveRDS(df, cache_file)
  
  return(df)
}