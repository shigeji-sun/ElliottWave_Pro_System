# app.R
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# モジュールの読み込み
source("modules/fileInput_module.R")
source("modules/plot_module.R")
source("modules/oscillator_module.R")
source("modules/debug_module.R")

# UI定義 (提示された成功事例をそのまま採用)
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

# サーバー定義 (callModule の引数エラーを回避する標準形式)
server <- function(input, output, session) {
  # ファイル読み込み
  df_reactive <- callModule(fileInputServer, "file_module")
  
  # OHLCローソク足
  callModule(plotModuleServer, "plot_output", df_reactive)
  
  # 複数オシレータ表示 (reactiveとして渡す)
  osc_sel <- reactive({ input$oscillator })
  callModule(oscillatorModuleServer, "osc_output", df_reactive, osc_sel)
  
  # 全列デバッグ表示
  callModule(debugModuleServer, "debug_output", df_reactive)
}

shinyApp(ui, server)
