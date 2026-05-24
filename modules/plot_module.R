library(shiny)
library(plotly)
source("R/plotting.R")
plotModuleServer <- function(id, df_reactive) {
  moduleServer(id, function(input, output, session) {
    output$plot_output <- renderPlotly({
      df <- df_reactive()
      req(df)
      plot_ohlc(df)
    })
  })
}
