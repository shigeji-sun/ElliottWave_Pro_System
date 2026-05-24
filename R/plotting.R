# R/plotting.R
library(plotly)

plot_ohlc <- function(df) {
  # データの生存確認
  if(is.null(df) || nrow(df) == 0) return(NULL)
  
  plot_ly(df, x = ~datetime, type = "candlestick",
          open = ~Open, high = ~High, low = ~Low, close = ~Close,
          increasing = list(line = list(color = 'black')),
          decreasing = list(line = list(color = 'black'))) %>%
    layout(xaxis = list(rangeslider = list(visible = FALSE)))
}
