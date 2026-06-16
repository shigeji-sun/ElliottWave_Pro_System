# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
load_data <- function(file_path, debug_mode = FALSE) {
  gate <- list(num = 0, name = "待機中")
  tryCatch({
    # 第1関門: 物理存在チェック
    gate <- list(num = 1, name = "物理アクセス")
    if (!file.exists(file_path)) stop("ファイルが物理的に存在しません。")
    
    # 第2関門: CSV読込 (BOM対応)
    gate <- list(num = 2, name = "CSV解析")
    df <- read.csv(file_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
    
    # 第3関門: 日時合体・UTC強制
    gate <- list(num = 3, name = "時刻軸(UTC)統一")
    # 日付と時間を合体させ、強制的に UTC でパース
    dt_str <- paste(as.character(df[[1]]), as.character(df[[2]]))
    df$datetime_posix <- lubridate::parse_date_time(dt_str, orders = "Ymd HMS", tz = "UTC")
    
    if (any(is.na(df$datetime_posix))) stop("日時のパースに失敗しました。")
    
    # 第4関門: 列名標準化
    gate <- list(num = 4, name = "供給監査")
    names(df)[3:6] <- c("Open", "High", "Low", "Close")
    
    return(df)
  }, error = function(e) {
    # 監査ボードに渡すための特殊エラーオブジェクトを生成
    err_obj <- structure(
      list(message = e$message, gate = gate),
      class = c("audit_error", "error", "condition")
    )
    stop(err_obj)
  })
}