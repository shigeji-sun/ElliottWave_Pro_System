# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
source("global.R")
source("R/wave_logic.R")

csv_files <- list.files(pattern="\\.csv$", recursive=TRUE)
csv_files <- csv_files[!grepl("(_archives_legacy|agent-core|logs)", csv_files)]
csv_choices <- if(length(csv_files) > 0) setNames(csv_files, basename(csv_files)) else c("なし" = "")

ui <- fluidPage(
  titlePanel("ElliottWave Pro - Absolute Precision"),
  sidebarLayout(
    sidebarPanel(
      h4("📈 分析設定"), selectInput("main_select", "解析対象ファイル", choices = csv_choices),
      uiOutput("date_picker_ui"), numericInput("num_bars", "表示本数", 200, min=50), hr(),
      h4("📊 波動感度"), sliderInput("zz_sens", "ZigZag感度 (%)", 0.1, 5, 1.0, step=0.1),
      checkboxGroupInput("selected_indicators", "適用ツール:", choices = c("ZigZag (Wave Count)", "Fibonacci Levels"), selected = c("ZigZag (Wave Count)")),
      hr(), 
      selectInput("draw_mode", "描画:", choices = c("閲覧 (Pan)"="none", "矩形 (Rect)"="rect", "文字 (Text)"="text")),
      actionButton("clear_draw", "🗑️ 全消去", class="btn-danger")
    ),
    mainPanel(tabsetPanel(tabPanel("📈 チャート", shinycssloaders::withSpinner(plotlyOutput("mtf_plot", height="750px"))),
                          tabPanel("🔍 リアル監査", EW_Pro_AuditUI("audit_engine"))))
  )
)

server <- function(input, output, session) {
  raw_data <- reactive({ req(input$main_select); load_data(input$main_select) })
  user_shapes <- reactiveVal(list())
  
  output$date_picker_ui <- renderUI({
    df <- raw_data(); req(df); dt <- df$datetime_posix[1]
    tagList(dateInput("start_date", "開始日", value = as.Date(dt)), 
            selectInput("start_hour", "時", sprintf("%02d", 0:23), format(dt, "%H")))
  })
  
  loaded_data <- reactive({
    df <- raw_data(); req(df, input$start_date)
    start_dt <- as.POSIXct(paste(input$start_date, input$start_hour, "00"), tz="Asia/Tokyo")
    idx <- which.min(abs(as.numeric(df$datetime_posix) - as.numeric(start_dt)))
    df_sub <- df[idx:min(nrow(df), idx + input$num_bars - 1), ]
    df_sub$x_label <- format(df_sub$datetime_posix, "%Y-%m-%d %H:%M:%S")
    df_sub
  })
  
  output$mtf_plot <- renderPlotly({
    df <- loaded_data(); req(df)
    
    # チャート描画の起点
    p <- plot_ly(df, x = ~x_label, source = "A") %>%
      add_trace(type="candlestick", open=~Open, high=~High, low=~Low, close=~Close, 
                increasing=list(line=list(color="black", width=1), fillcolor="rgba(0,0,0,0)"), 
                decreasing=list(line=list(color="black", width=1), fillcolor="rgba(0,0,0,0)"))
    
    if ("ZigZag (Wave Count)" %in% input$selected_indicators) {
      zz <- TTR::ZigZag(df[,c("High","Low")], change = input$zz_sens, percent = TRUE)
      labels_df <- calculate_elliott_labels(df, zz)
      
      if(!is.null(labels_df)) {
        # 【物理同期】x軸に df$x_label[labels_df$idx] を指定し、ローソク足と完全に位置を合わせる
        p <- p %>% add_lines(x = df$x_label[labels_df$idx], y = labels_df$price, 
                             name = "ZigZag", line = list(color="red", width=1.5), inherit = FALSE)
        
        p <- p %>% add_markers(x = df$x_label[labels_df$idx], y = labels_df$price, 
                               text = labels_df$label, mode = "markers+text", 
                               textposition = "top center", 
                               textfont = list(size = 14, color = "blue"), 
                               marker = list(opacity = 0), inherit = FALSE)
      }
    }
    
    p %>% layout(xaxis=list(type="category", title=""), 
                 yaxis=list(type="log", title="Price (Log Scale)"), 
                 shapes = user_shapes(),
                 dragmode = switch(input$draw_mode, "rect"="drawrect", "text"="drawrect", "pan")) %>% 
      event_register("plotly_relayout")
  })
  
  observeEvent(event_data("plotly_relayout", source = "A"), {
    ed <- event_data("plotly_relayout", source = "A")
    if(!is.null(ed$shapes)) user_shapes(ed$shapes)
  })
  
  observeEvent(input$clear_draw, { user_shapes(list()) })
  EW_Pro_AuditServer("audit_engine", constraints = list(path = reactive({ input$main_select })))
}
shinyApp(ui, server)