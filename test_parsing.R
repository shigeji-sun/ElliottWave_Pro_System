# test_parsing.R
library(lubridate)

df <- read.csv("C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/tests/test-data/1min.csv", check.names=FALSE, stringsAsFactors=FALSE, fileEncoding="UTF-8-BOM")
names(df) <- gsub('^[^[:alnum:]\u4e00-\u9faf]+', '', names(df))
names(df) <- gsub('["\']', '', names(df))
nms <- names(df)
print(paste("Columns:", paste(nms, collapse=", ")))

date_col <- nms[grepl("日付|Date", nms, ignore.case=TRUE)][1]
time_col <- nms[grepl("時間|Time", nms, ignore.case=TRUE)][1]

print(paste("Date col:", date_col))
print(paste("Time col:", time_col))

dt_str <- paste(as.character(df[[date_col]]), as.character(df[[time_col]]))
print(paste("Sample dt_str:", dt_str[1]))

dt <- parse_date_time(dt_str, orders = c("Ymd HMS", "Ymd HM", "Ymd T", "mdY HM", "dmY HM", "YmdHMS"), quiet = TRUE)
print(paste("Parsed DateTime[1]:", dt[1]))
print(paste("Any NA:", any(is.na(dt))))
