# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
# 2. R/load_data.R の修正（不沈艦パケットの送出）
# エラー情報を監査モジュールへ正確に渡すための、引数不備を解消した最終版です。

library(dplyr)
library(lubridate)

load_data <- function(file_path, debug_mode = FALSE) {
  gate <- list(num = 0, name = "待機中")
  tryCatch({
    # 関門1: 物理アクセス
    gate <- list(num = 1, name = "物理アクセス")
    if (!file.exists(file_path)) stop("ファイルが見つかりません。")
    
    # (中略：Gate 2〜4)
    # 関門3: 物理列位置固定
    gate <- list(num = 3, name = "供給監査")
    df <- read.csv(file_path, skip = 0, header = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
    # (中略)
    
    return(df)
  }, error = function(e) {
    if (inherits(e, "audit_error")) stop(e)
    # スタックトレースをキャプチャして独自エラーとして再送出
    tb_msg <- paste(capture.output(traceback(6)), collapse = "\n")
    err_obj <- structure(
      list(message = e$message, gate = gate, traceback = tb_msg),
      class = c("audit_error", "error", "condition")
    )
    stop(err_obj)
  })
}