# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R

load_data <- function(file_path) {
  df <- read.csv(file_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
  
  pure_date <- gsub("T.*", "", as.character(df[[1]]))
  raw_time  <- as.character(df[[2]])
  pure_time <- gsub(".*T(.*)Z.*", "\\1", raw_time)
  dt_str    <- paste(pure_date, pure_time)
  
  # UTC変換
  df$datetime_posix <- lubridate::parse_date_time(dt_str, orders = c("Ymd HMS", "Y/m/d HMS"), tz = "UTC")
  
  if (all(is.na(df$datetime_posix))) {
    df$datetime_posix <- as.POSIXct(dt_str, tz = "UTC")
  }
  
  if (all(is.na(df$datetime_posix))) {
    msg <- paste("日時解析失敗。サンプル:", head(dt_str, 1))
    stop(msg)
  }
  
  names(df)[3:6] <- c("Open", "High", "Low", "Close")
  df <- df[!is.na(df$datetime_posix), ]
  return(df)
}