library(dplyr)
library(lubridate)
load_data <- function(file_path, round_unit = NULL) {
  # 警告を抑制しつつ、確実に日本語(CP932)で読み込む
  df <- suppressWarnings({
    tryCatch({
      read.csv(file_path, stringsAsFactors=F, check.names=F, fileEncoding="CP932")
    }, error = function(e) {
      read.csv(file_path, stringsAsFactors=F, check.names=F, fileEncoding="UTF-8")
    })
  })

  col_map <- c("日付"="Date", "時間"="Time", "始値"="Open", "高値"="High", "安値"="Low", "終値"="Close", "出来高"="Volume")
  names(df) <- ifelse(names(df) %in% names(col_map), col_map[names(df)], names(df))
  dt_str <- if(all(c("Date","Time") %in% names(df))) paste(df$Date, df$Time) else df$Date
  df$datetime <- parse_date_time(dt_str, orders = c("Ymd HMS", "Ymd HM", "Y/m/d H:M", "Y/m/d H:M:S"))
  if(all(is.na(df$datetime))) stop("日付解析失敗")
  for(col in c("Open","High","Low","Close")) df[[col]] <- as.numeric(gsub("[^0-9.]","",as.character(df[[col]])))
  if(!is.null(round_unit) && round_unit != "なし"){
    df <- df %>% mutate(datetime=floor_date(datetime, unit=round_unit)) %>% group_by(datetime) %>% 
      summarise(Open=first(Open), High=max(High, na.rm=T), Low=min(Low, na.rm=T), Close=last(Close), .groups="drop")
  }
  return(as.data.frame(df))
}