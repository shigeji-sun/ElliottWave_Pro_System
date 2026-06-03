# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R

load_data <- function(file_path) {
  # 関門情報をパッケージ化
  gate <- list(num = 0, name = "待機中")
  
  tryCatch({
    # 関門1
    gate <- list(num = 1, name = "物理アクセス")
    if (!file.exists(file_path)) stop("ファイル未検出。")
    raw <- readLines(file_path, n = 50, warn = FALSE)
    
    # 関門2
    gate <- list(num = 2, name = "真の開始地点特定")
    start_idx <- grep("[0-9]{4}[-/][0-9]{2}[-/][0-9]{2}", raw)[1]
    if (is.na(start_idx)) stop("有効な日付パターンが見つかりません。")
    
    # 関門3
    gate <- list(num = 3, name = "物理列位置固定")
    df <- read.csv(file_path, skip = start_idx - 1, header = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
    if (ncol(df) < 6) stop("列数不足（6列必要）。")
    names(df)[1:6] <- c("d_raw", "t_raw", "Open", "High", "Low", "Close")
    
    # 関門4
    gate <- list(num = 4, name = "日時再構築")
    df$d_str <- substr(as.character(df$d_raw), 1, 10)
    df$t_str <- gsub(".*T|Z", "", as.character(df$t_raw))
    df$datetime_posix <- as.POSIXct(paste(df$d_str, df$t_str), format="%Y-%m-%d %H:%M:%S", tz="Asia/Tokyo")
    if (any(is.na(df$datetime_posix))) stop("時間軸が物理的に破壊されています。")
    
    # 関門5
    gate <- list(num = 5, name = "数値整合性")
    df$Open <- as.numeric(df$Open); df$High <- as.numeric(df$High)
    df$Low  <- as.numeric(df$Low);  df$Close <- as.numeric(df$Close)
    if (any(is.na(df$Open))) stop("価格データに不純物が混入しています。")
    
    return(df)
  }, error = function(e) {
    # 第4層（Traceback）へ渡すための詳細レポート
    stop(paste0("【第 ", gate$num, " 関門（", gate$name, "）で不備検知】\n", e$message))
  })
}