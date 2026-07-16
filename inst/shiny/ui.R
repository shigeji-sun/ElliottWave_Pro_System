
#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/inst/shiny/ui.R
library(shiny)

ui <- fluidPage(
  titlePanel("ローソク足＋オシレーター表示"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("file_csv", "CSVファイル選択", accept = ".csv"),
      
      dateRangeInput(
        "date_range", "表示期間",
        start = Sys.Date() - 30,
        end   = Sys.Date()
      ),
      
      selectInput(
        "color_incr", "陽線色",
        choices = c("黒", "赤", "緑"),
        selected = "黒"
      ),
      
      selectInput(
        "color_decr", "陰線色",
        choices = c("黒", "赤", "緑"),
        selected = "黒"
      ),
      
      checkboxGroupInput(
        "indicators", "表示オシレーター",
        choices = c("RSI", "MACD", "SMA"),
        selected = c("RSI")
      ),
      
      actionButton("save_cache", "キャッシュ保存"),
      actionButton("clear_cache", "キャッシュ削除"),
      
      hr(),
      verbatimTextOutput("debugInfo")
    ),
    
    mainPanel(
      DT::DTOutput("dataTable"),
      plotly::plotlyOutput("candlePlot"),
      DT::DTOutput("cacheTable")
    )
  )
)
