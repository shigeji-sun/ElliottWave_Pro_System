# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R

ui <- fluidPage(
  titlePanel("ElliottWave Pro System v8.0 [Major Reform]"),
  sidebarLayout(
    sidebarPanel(
      wellPanel(
        h4("📊 データ供給設定"),
        selectInput("main_select", "データ選択", list.files("data", pattern="\\.csv$")),
        uiOutput("date_picker_ui"),
        numericInput("num_bars", "表示本数", 100, min = 50, max = 500)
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
  
  # 【心臓部】データ供給ライン（UTC統一・監査付）
  raw_data <- reactive({
    req(input$main_select)
    df <- tryCatch({
      load_data(file.path("data", input$main_select))
    }, error = function(e) {
      # 事故記録への自動書き込み
      log_crash_trace(e, if(inherits(e, "audit_error")) e$gate else list(name="不明"))
      return(NULL)
    })
    return(df)
  })
  
  # 【UI】期間選定（データの先頭日時を自動セット）
  output$date_picker_ui <- renderUI({
    df <- raw_data(); if (is.null(df)) return(helpText("⚠️ 供給不備：データ読込エラー"))
    dt <- df$datetime_posix[1]
    tagList(
      dateInput("start_date", "開始基準日", value = as.Date(dt)),
      selectInput("start_hour", "時", choices = sprintf("%02d", 0:23), selected = format(dt, "%H"))
    )
  })
  
  # 【描画】Plotlyによる実戦チャート表示
  output$mtf_plot <- renderPlotly({
    df <- raw_data(); req(df)
    
    # 成功事例の描画ロジックを流用（中空ローソク足）
    plot_ly(df, x = ~datetime_posix, type = "candlestick",
            open = ~Open, high = ~High, low = ~Low, close = ~Close,
            increasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)"),
            decreasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)")) %>%
      layout(
        xaxis = list(rangeslider = list(visible = FALSE), title = ""),
        yaxis = list(title = "Price", tickformat = ".2f"),
        dragmode = "pan"
      )
  })
  
  # 監査モジュールの起動
  EW_Pro_AuditServer("audit_module", list(path = reactive({ file.path("data", input$main_select) })))
}

shinyApp(ui, server)