# modules/EW_Pro_PlotModule_v2.R
# ElliottWave Pro - メインチャート表示モジュール (UI/Server同期版)

library(shiny)
library(plotly)

# 司令塔 app.R が呼び出す UI窓口
EW_Pro_PlotUI <- function(id) {
  ns <- NS(id)
  plotlyOutput(ns("plot_output"))
}

# サーバー側のロジック
EW_Pro_PlotServer <- function(id, df_reactive) {
  moduleServer(id, function(input, output, session) {
    output$plot_output <- renderPlotly({
      df <- df_reactive()
      req(df, nrow(df) > 0)
      
      # R/plotting.R の描画関数を呼び出し
      plot_ohlc(df)
    })
  })
}
