# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# global.R が読み込まれていることを前提に、物理的な実在を確認します

# UI評価時に DATA_DIR が存在しないエラーを防ぐための最終防衛線
if(!exists("DATA_DIR")) {
  BASE_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
  DATA_DIR <- file.path(BASE_DIR, "tests/test-data")
}

ui <- fluidPage(
  titlePanel("ElliottWave Pro System v8.2 [Physical Integrity Edition]"),
  sidebarLayout(
    sidebarPanel(
      wellPanel(
        h4("📊 データ供給設定"),
        # list.files 自体に絶対パスを渡し、環境依存を排除
        selectInput("main_select", "データ選択", 
                    choices = sort(list.files(DATA_DIR, pattern = "\\.csv$"))),
        uiOutput("date_picker_ui"),
        numericInput("num_bars", "表示本数", 100, min = 50)
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("📈 チャート", plotlyOutput("mtf_plot", height = "700px")),
        tabPanel("🛡️ 監査ボード", EW_Pro_AuditUI("audit_module"))
      )
    )
  )
)

server <- function(input, output, session) {
  # 事故記録への書き込み先も絶対パスで固定
  CRASH_LOG <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/logs/crash_trace.log"
  
  raw_data <- reactive({
    req(input$main_select)
    df <- tryCatch({
      load_data(file.path(DATA_DIR, input$main_select))
    }, error = function(e) {
      write(paste(format(Sys.time()), "[LoadEngine]", e$message), CRASH_LOG, append = TRUE)
      return(NULL)
    })
    return(df)
  })
  
  output$date_picker_ui <- renderUI({
    df <- raw_data()
    if (is.null(df) || nrow(df) == 0) return(div(style="color:red;", "❌ 日時解析失敗"))
    dateInput("start_date", "開始基準日", value = as.Date(df$datetime_posix[1]))
  })
  
  output$mtf_plot <- renderPlotly({
    df <- raw_data(); req(df, input$start_date)
    plot_ly(df[1:input$num_bars, ], x = ~datetime_posix, type = "candlestick",
            open = ~Open, high = ~High, low = ~Low, close = ~Close) %>%
      layout(xaxis = list(rangeslider = list(visible = FALSE)), dragmode = "pan")
  })
  
  EW_Pro_AuditServer("audit_module", NULL)
}

shinyApp(ui, server)