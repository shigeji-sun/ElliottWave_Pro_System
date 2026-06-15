# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R 
# app.R
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# リセットされたクリーンなUI定義
ui <- fluidPage(
  titlePanel("ElliottWave Pro System"),
  sidebarLayout(
    sidebarPanel(
      selectInput("main_select", "データ選択", list.files("data", pattern="\\.csv$")),
      uiOutput("date_picker_ui"), # 動的UI
      numericInput("num_bars", "表示本数", 100, 50, 500)
    ),
    mainPanel(
      plotlyOutput("mtf_plot", height = "700px")
    )
  )
)

server <- function(input, output, session) {
  # データのリアクティブ読込
  raw_data <- reactive({
    req(input$main_select)
    load_data(file.path("data", input$main_select))
  })
  
  # 期間選定UIの動的生成
  output$date_picker_ui <- renderUI({
    df <- raw_data(); req(df)
    dt <- df$datetime_posix[1]
    tagList(
      dateInput("start_date", "開始基準日", value = as.Date(dt)),
      selectInput("start_hour", "時", sprintf("%02d", 0:23), format(dt, "%H"))
    )
  })
  
  # チャート描画ロジック（以下略）
}

shinyApp(ui, server)
