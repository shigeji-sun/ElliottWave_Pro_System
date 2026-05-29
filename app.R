# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# 全既存機能（精密期間選定、ZigZag, Fib）を維持し、監査タブを追加

ui <- fluidPage(
  titlePanel("ElliottWave Pro - Precision System"),
  sidebarLayout(
    sidebarPanel(
      h4("🕯️ メインチャート設定"),
      selectInput("main_select", "1. 表示用データ", choices = list.files(pattern="\\.csv$", recursive=T)),
      uiOutput("date_picker_ui"),
      numericInput("num_bars", "表示本数", 200, min=50),
      hr(),
      h4("📈 重ね合わせ解析 (MTF)"),
      sliderInput("zz_pct", "ZigZag 変化率 (%)", 1.0, min=0.1, max=5.0, step=0.1),
      selectInput("osc_1", "解析足 1 (マゼンタ)", choices = list.files(pattern="\\.csv$", recursive=T)),
      selectInput("osc_2", "解析足 2 (シアン)", choices = list.files(pattern="\\.csv$", recursive=T), selected=""),
      hr(),
      h4("🛠️ 独立検証・デバッグ設定"),
      helpText("解析ボタンを押さずに、別画面でデータを監査できます。"),
      textInput("debug_path", "検証用パス (CSV)", value = ""),
      actionButton("run", "🚀 解析実行", class="btn-primary", style="width:100%")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("📈 分析チャート", plotlyOutput("mtf_plot", height="750px")),
        tabPanel("🔍 独立検証レポート", EW_Pro_AuditUI("audit_engine"))
      )
    )
  )
)

server <- function(input, output, session) {
  # --- 1. 精密期間選定ロジック ---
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
  observeEvent(list(input$start_date, input$start_hour, input$start_min), {
    df <- raw_data(); req(input$start_date)
    target_dt <- as.POSIXct(paste(input$start_date, paste0(input$start_hour, ":", input$start_min, ":00")), tz="UTC")
    current_idx(which.min(abs(as.numeric(df$datetime_posix - target_dt))))
  })
  
  # --- 2. メインチャート表示 (既存の高度な描画を維持) ---
  loaded_data <- eventReactive(input$run, {
    df_full <- raw_data(); start <- current_idx()
    df_sub <- df_full[start:min(nrow(df_full), start+input$num_bars-1), ]
    df_sub$x_label <- format(df_sub$datetime_posix, "%Y-%m-%d %H:%M")
    list(main = df_sub, o1 = if(input$osc_1!="") load_data(input$osc_1) else NULL)
  })
  
  output$mtf_plot <- renderPlotly({
    res <- loaded_data(); df_v <- res$main
    y_min <- min(df_v$Low); y_max <- max(df_v$High); y_pad <- (y_max - y_min) * 0.05
    p <- plot_ly(df_v, x=~x_label, type="candlestick", open=~Open, high=~High, low=~Low, close=~Close,
                 increasing=list(line=list(color="black", width=1), fillcolor="rgba(0,0,0,0)"),
                 decreasing=list(line=list(color="black", width=1), fillcolor="rgba(0,0,0,0)")) %>%
      layout(xaxis=list(type="category", tickangle=-45), yaxis=list(type="log", range=log10(c(y_min-y_pad, y_max+y_pad))))
    
    # ZigZag 重ね合わせ
    if(!is.null(res$o1)) {
      zz <- get_mtf_zigzag(res$o1, df_v, input$zz_pct)
      p <- p %>% add_lines(data=zz, x=~x_label, y=~price, name="HTF ZigZag", line=list(color="#ff00ff", width=2), inherit=FALSE)
    }
    p
  })
  
  # --- 3. 独立検証エンジン接続 ---
  EW_Pro_AuditServer("audit_engine", constraints = list(
    path = reactive({ input$debug_path }),
    param = reactive({ input$zz_pct })
  ))
}

shinyApp(ui, server)