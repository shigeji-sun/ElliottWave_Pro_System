library(shiny)
debugModuleServer <- function(id, df_reactive) {
  moduleServer(id, function(input, output, session) {
    output$debug_output <- renderTable({
      df <- df_reactive()
      req(df)
      head(df, 30)
    })
  })
}
