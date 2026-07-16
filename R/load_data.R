#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/load_data.R
#' CSVデータを読み込む
#'
#' @param path CSVファイルのパス
#' @param encoding 文字コード
#' @return data.frame
#' @export
load_data <- function(path, encoding = "UTF-8") {
  stopifnot(file.exists(path))
  
  utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    fileEncoding = encoding,
    check.names = FALSE
  )
}
