# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# R/load_data.R
library(dplyr)
library(lubridate)

load_data <- function(file_path) {
  # ゲート管理変数の初期化
  gate_status <- "待機中"
  
  tryCatch({
    # 関門1: 物理アクセス
    gate_status <- "Gate 1: Physical Access"
    if (!file.exists(file_path)) stop("CSVファイルが見つかりません。")
    
    # 関門2: 真の開始地点特定（ヘッダーと空行のスキップ）
    gate_status <- "Gate 2: Header Detection"
    raw_lines <- readLines(file_path, n = 50, warn = FALSE)
    start_idx <- grep("[0-9]{4}[-/][0-9]{2}[-/][0-9]{2}", raw_lines)[1]
    
    # 関門3: 物理列位置固定
    gate_status <- "Gate 3: Column Alignment"
    df <- read.csv(file_path, skip = start_idx - 1, header = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
    names(df)[1:6] <- c("d_raw", "t_raw", "Open", "High", "Low", "Close")
    
    # 関門4: 日時再構築（lubridateによる精密パース）
    gate_status <- "Gate 4: DateTime Reconstruction"
    df$d_str <- substr(as.character(df$d_raw), 1, 10)
    df$t_str <- gsub(".*T|Z", "", as.character(df$t_raw))
    df$datetime_posix <- as.POSIXct(paste(df$d_str, df$t_str), format="%Y-%m-%d %H:%M:%S", tz="Asia/Tokyo")
    
    # 関門5: 数値整合性
    gate_status <- "Gate 5: Price Numeric Integrity"
    df <- df %>% mutate(across(c(Open, High, Low, Close), as.numeric))
    
    return(df)
  }, error = function(e) {
    # 作為的な回避はせず、エラーと現在のゲート位置を正直に出力する
    stop(sprintf("\n[供給監査不合格] %s にて停止。\n詳細: %s", gate_status, e$message))
  })
}