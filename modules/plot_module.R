#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/modules/plot_module.R
library(shiny)
library(plotly)

plotModuleServer <- function(id, df_reactive) {
  moduleServer(id, function(input, output, session) {
    output$plot_output <- renderPlotly({
      df <- df_reactive()
      req(df)
      plot_ohlc(df)
    })
  })
}
