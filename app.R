# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# ※ libraryやsourceは global.R が担当するため、ここは配線のみ

ui <- fluidPage(
  titlePanel("ElliottWave Pro - Standardized System"),
  sidebarLayout(
    sidebarPanel(
      h4("🕯️ メインチャート設定"),
      # 相対パスでファイルリストを取得し、二重連結を防止
      selectInput("main_select", "1. 表示用データ", choices = list.files(pattern="\\.csv$", recursive=T)),
      uiOutput("date_picker_ui"),
      numericInput("num_bars", "表示本数", 200, min=50),
      hr(),
      h4("🛠️ デバッグ・独立検証"),
      textInput("debug_path", "検証用パス (CSV)", value = ""),
      actionButton("run", "🚀 解析実行", class="btn-primary", style="width:100%")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("📈 分析チャート", plotlyOutput("mtf_plot", height="750px")),
        tabPanel("🔍 独立検証", EW_Pro_AuditUI("audit_engine"))
      )
    )
  )
)

server <- function(input, output, session) {
  # 既存の精密期間選定機能
  current_idx <- reactiveVal(1)
  raw_data <- reactive({ req(input$main_select); load_data(input$main_select) })
  
  output$date_picker_ui <- renderUI({
    df <- raw_data(); current_dt <- df$datetime_posix[current_idx()]
    tagList(
      dateInput("start_date", "開始日", value = as.Date(current_dt)),
      fluidRow(column(6, selectInput("start_hour", "時", sprintf("%02d", 0:23), format(current_dt, "%H"))),
               column(6, selectInput("start_min", "分", sprintf("%02d", 0:59), format(current_dt, "%M"))))
    )
  })
  
  # チャート描画ロジック
  loaded_data <- eventReactive(input$run, {
    df_full <- raw_data(); start <- current_idx()
    df_sub <- df_full[start:min(nrow(df_full), start+input$num_bars-1), ]
    df_sub$x_label <- format(df_sub$datetime_posix, "%Y-%m-%d %H:%M")
    list(main = df_sub)
  })
  
  output$mtf_plot <- renderPlotly({
    res <- loaded_data(); df_v <- res$main
    plot_ly(df_v, x=~x_label, type="candlestick", open=~Open, high=~High, low=~Low, close=~Close,
            increasing=list(line=list(color="black", width=1), fillcolor="rgba(0,0,0,0)"),
            decreasing=list(line=list(color="black", width=1), fillcolor="rgba(0,0,0,0)")) %>%
      layout(xaxis=list(type="category"), yaxis=list(type="log"))
  })
  
  # 独立検証エンジンへの配線
  EW_Pro_AuditServer("audit_engine", constraints = list(
    path = reactive({ input$debug_path }),
    param = reactive({ "1.0" })
  ))
}

shinyApp(ui, server)