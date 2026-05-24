# app.R
library(shiny)
source("modules/fileInput_module.R")
source("modules/plot_module.R")
source("modules/oscillator_module.R")
source("modules/debug_module.R")

ui <- fluidPage(
  titlePanel("DebugTool7 完全版"),
  sidebarLayout(
    sidebarPanel(
      fileInputUI("file_module"),
      selectInput("round_unit", "丸め単位",
                  choices=c("なし","1 min","5 min","15 min","30 min","45 min","60 min"),
                  selected="5 min"),
      checkboxGroupInput("oscillator", "表示オシレータ",
                         choices=c("RSI","MACD","Stochastic","CCI","Williams %R"),
                         selected=c("RSI","MACD"))
    ),
    mainPanel(
      plotlyOutput("plot_output"),
      plotlyOutput("osc_output"),
      tableOutput("debug_output")
    )
  )
)

server <- function(input, output, session) {
  df <- callModule(fileInputServer, "file_module")
  
  # OHLCローソク足
  callModule(plotModuleServer, "plot_output", df)
  
  # 複数オシレータ表示
  callModule(oscillatorModuleServer, "osc_output", df, reactive(input$oscillator))
  
  # 全列デバッグ表示
  callModule(debugModuleServer, "debug_output", df)
}

shinyApp(ui, server)
