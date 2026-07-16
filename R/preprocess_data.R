#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/preprocess_data.R
#' データを前処理して DateTime 列を作る
#'
#' @param df 読み込んだデータフレーム
#' @return 前処理済みデータフレーム
#' @export
preprocess_data <- function(df) {
  stopifnot(is.data.frame(df))
  
  required_cols <- c("日付", "時間", "始値", "高値", "安値", "終値", "出来高")
  missing_cols <- setdiff(required_cols, names(df))
  
  if (length(missing_cols) > 0) {
    stop("必要な列が不足しています: ", paste(missing_cols, collapse = ", "))
  }
  
  num_cols <- c("始値", "高値", "安値", "終値", "出来高")
  for (col in num_cols) {
    df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  }
  
  dt_str <- paste(df[["日付"]], df[["時間"]])
  
  df$DateTime <- suppressWarnings(
    as.POSIXct(dt_str, tz = "Asia/Tokyo")
  )
  
  if (all(is.na(df$DateTime))) {
    df$DateTime <- suppressWarnings(
      as.POSIXct(dt_str, format = "%Y-%m-%d %H:%M:%S", tz = "Asia/Tokyo")
    )
  }
  
  if (all(is.na(df$DateTime))) {
    df$DateTime <- suppressWarnings(
      as.POSIXct(dt_str, format = "%Y/%m/%d %H:%M:%S", tz = "Asia/Tokyo")
    )
  }
  
  if (all(is.na(df$DateTime))) {
    stop("DateTime の変換に失敗しました。日付・時間の形式を確認してください。")
  }
  
  df
}
