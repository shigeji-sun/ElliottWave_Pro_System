#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/plot_candlestick.R
library(plotly)
#' ローソク足チャートを作成する
#'
#' @param df 前処理済みデータフレーム
#' @param color_incr 陽線の色
#' @param color_decr 陰線の色
#' @return plotly オブジェクト
#' @export
plot_candlestick <- function(df, color_incr = "red", color_decr = "black") {
  stopifnot(is.data.frame(df))
  
  required_cols <- c("DateTime", "始値", "高値", "安値", "終値")
  missing_cols <- setdiff(required_cols, names(df))
  
  if (length(missing_cols) > 0) {
    stop("必要な列が不足しています: ", paste(missing_cols, collapse = ", "))
  }
  
  plotly::plot_ly(
    df,
    x = ~DateTime,
    type = "candlestick",
    open = ~始値,
    high = ~高値,
    low = ~安値,
    close = ~終値,
    increasing = list(line = list(color = color_incr)),
    decreasing = list(line = list(color = color_decr))
  ) |>
    plotly::layout(
      xaxis = list(title = "日時"),
      yaxis = list(title = "価格")
    )
}
