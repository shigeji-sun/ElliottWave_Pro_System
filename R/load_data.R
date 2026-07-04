#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
#' 拡張子自動判別・時系列ソート・LOCF補完付き読み込み関数
#' 
#' @param file_path 読み込み対象ファイルのフルパス
#' @return 整形済みのデータフレーム
#' @export
load_data <- function(file_path) {
  if (!file.exists(file_path)) {
    warning(paste("ファイルが見つかりません:", file_path))
    return(NULL)
  }
  
  df <- tryCatch({
    readRDS(file_path)
  }, error = function(e) {
    tryCatch({
      read.csv(file_path, stringsAsFactors = FALSE)
    }, error = function(e2) {
      return(NULL)
    })
  })
  
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(NULL)
  
  names(df) <- gsub("^DateTime$", "datetime", names(df), ignore.case = TRUE)
  names(df) <- gsub("^Open$", "open", names(df), ignore.case = TRUE)
  names(df) <- gsub("^High$", "High", names(df), ignore.case = TRUE)
  names(df) <- gsub("^Low$", "Low", names(df), ignore.case = TRUE)
  names(df) <- gsub("^Close$", "close", names(df), ignore.case = TRUE)
  
  if (!"datetime_posix" %in% names(df) && "datetime" %in% names(df)) {
    df$datetime_posix <- as.POSIXct(df$datetime, format="%Y-%m-%d %H:%M:%S")
    if (all(is.na(df$datetime_posix))) {
      df$datetime_posix <- as.POSIXct(df$datetime, format="%Y/%m/%d %H:%M")
    }
  }
  
  if (!"datetime_posix" %in% names(df)) return(NULL)
  
  df <- df %>% dplyr::arrange(datetime_posix)
  df <- df %>% tidyr::fill(open, High, Low, close, .direction = "down")
  df <- df %>% tidyr::fill(open, High, Low, close, .direction = "up")
  
  return(df)
}