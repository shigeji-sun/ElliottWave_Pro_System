# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
library(dplyr)
library(lubridate)

load_data <- function(file_path) {
  trace <- list(op = "初期化", line = 6, cmd = "start")
  tryCatch({
    # 工程 1
    trace <- list(op = "物理ファイル読み込み", line = 10, cmd = "read.csv")
    df <- read.csv(file_path, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM")
    if (nrow(df) == 0) stop("データが0行、または空のファイルです。")
    
    # 工程 2
    trace <- list(op = "列の位置特定", line = 14, cmd = "names(df)[1:6] <- ...")
    if (ncol(df) < 6) stop(paste("列数が不足しています。必要: 6列 / 実測:", ncol(df)))
    names(df)[1:6] <- c("d_raw", "t_raw", "Open", "High", "Low", "Close")
    
    # 工程 3
    trace <- list(op = "日付/時間の抽出と合成", line = 18, cmd = "paste(substr, gsub)")
    df$d_str <- substr(as.character(df$d_raw), 1, 10)
    df$t_str <- gsub(".*T|Z", "", as.character(df$t_raw))
    df$combined_text <- paste(df$d_str, df$t_str)
    
    # 工程 4
    trace <- list(op = "日時データ変換", line = 23, cmd = "as.POSIXct")
    df$datetime_posix <- as.POSIXct(df$combined_text, format="%Y-%m-%d %H:%M:%S", tz="Asia/Tokyo")
    
    if (any(is.na(df$datetime_posix))) {
      stop("変換に失敗した行を検知。時間軸が物理的に破壊されています。")
    }
    
    # 工程 5
    trace <- list(op = "数値型変換", line = 29, cmd = "as.numeric")
    df$Open <- as.numeric(df$Open); df$High <- as.numeric(df$High)
    df$Low  <- as.numeric(df$Low);  df$Close <- as.numeric(df$Close)
    
    return(df)
  }, error = function(e) {
    # 🛑 【物理証拠の強制保存】 失敗の瞬間にその場で書き出す
    log_file <- "ERROR_TRACEBACK.txt"
    err_report <- paste0(
      "【物理不備検知レポート】\n",
      "時刻: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n",
      "内容: ", e$message, "\n",
      "工程: ", trace$op, "\n",
      "行数: ", trace$line, "\n",
      "命令: ", trace$cmd, "\n\n",
      "【システム実行足跡 (Traceback)】\n",
      paste(capture.output(traceback(6)), collapse = "\n")
    )
    writeLines(err_report, log_file)
    
    # UI側へエラーを伝播
    stop(err_report)
  })
}