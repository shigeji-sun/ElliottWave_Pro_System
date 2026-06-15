# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R 

# ==============================================================================
# ElliottWave Pro System v8.0：多重防御・統合監査マップ
# ==============================================================================
# 【第1層：基盤監査 (Base Audit)】 - 【物理的環境】
#    R本体、ライブラリ、ファイルの「器」があるかを確認。
# 【第2層：論理監査 (Logic Audit)】 - 【脳（ロジック）の健全性】
#    ZigZagやエリオット計算式が「正しくロードされ、使える状態か」を確認。
# 【第3層：供給監査 (Supply Audit)】 - 【燃料（データ）の検品】
#    CSVを五段階関門で精査。
# 【第4層：事故記録 (Record Audit)】 - 【ブラックボックス】
#    事故の瞬間の足跡（Traceback）を保存・展示。
# ==============================================================================










# (憲法コメント...)
source("global.R")

ui <- fluidPage(
  titlePanel("ElliottWave Pro System v8.0"),
  sidebarLayout(
    sidebarPanel(
      h4("📈 分析対象選択"),
      selectInput("main_select", "CSVファイル", choices = csv_choices),
      # 🛠️ 【復元】期間選定UI
      uiOutput("date_picker_ui"),
      numericInput("num_bars", "表示本数", 200, min=50),
      hr(),
      h4("📊 波動エンジン"),
      # 🛠️ 【復元】ZigZag感度
      sliderInput("zz_sens", "ZigZag感度 (%)", 0.1, 5, 0.3, step=0.1),
      # 🛠️ 【復元】インジケーター選択
      checkboxGroupInput("selected_indicators", "適用ツール:", 
                         choices = c("ZigZag (Wave Count)"), selected = c("ZigZag (Wave Count)")),
      hr(),
      checkboxInput("debug_mode", "🛠️ 第3層：物理ブラウザ起動", FALSE),
      p(tags$small("※チェックして不備データを選ぶとコンソールで中断します。"))
    ),
    mainPanel(
      tabsetPanel(
        # 📈 チャートタブの完全復元
        tabPanel("📈 チャート", 
                 plotlyOutput("mtf_plot", height="800px") %>% withSpinner()),
        # 🔍 監査ボードの接続
        tabPanel("🔍 多重防御監査", EW_Pro_AuditUI("audit_engine"))
      )
    )
  )
)

server <- function(input, output, session) {
  # 供給ラインの接続
  raw_data <- reactive({
    tryCatch({ req(input$main_select); load_data(input$main_select, debug_mode = input$debug_mode) }, error = function(e) NULL)
  })
  
  # 期間選定の動的生成
  output$date_picker_ui <- renderUI({
    df <- raw_data(); req(df); dt <- df$datetime_posix[1]
    tagList(dateInput("start_date", "開始基準日", value = as.Date(dt)),
            selectInput("start_hour", "時", sprintf("%02d", 0:23), format(dt, "%H")))
  })
  
  # チャート用データのスライス
  loaded_data <- reactive({
    df <- raw_data(); req(df, input$start_date)
    start_dt <- as.POSIXct(paste(input$start_date, input$start_hour, "00"), tz="Asia/Tokyo")
    idx <- which.min(abs(as.numeric(df$datetime_posix) - as.numeric(start_dt)))
    df_sub <- df[idx:min(nrow(df), idx + input$num_bars - 1), ]
    df_sub$x_label <- format(df_sub$datetime_posix, "%Y-%m-%d %H:%M:%S")
    df_sub
  })
  
  # 📈 精密チャート描画 (Plotly)
  output$mtf_plot <- renderPlotly({
    df <- loaded_data(); req(df)
    p <- plot_ly(df, x = ~x_label, type="candlestick", open=~Open, high=~High, low=~Low, close=~Close, 
                 increasing=list(line=list(color="black", width=1), fillcolor="rgba(0,0,0,0)"), 
                 decreasing=list(line=list(color="black", width=1), fillcolor="rgba(0,0,0,0)"), name="価格")
    if ("ZigZag (Wave Count)" %in% input$selected_indicators) {
      zz_vec <- TTR::ZigZag(df[,c("High","Low")], change = input$zz_sens, percent = TRUE)
      labels_df <- calculate_elliott_labels(df, zz_vec)
      if(!is.null(labels_df)) {
        y_range <- max(df$High) - min(df$Low); y_offset <- y_range * 0.05
        p <- p %>% add_lines(x = df$x_label[labels_df$idx], y = labels_df$price, name = "ZigZag", 
                             line = list(color="red", width=1), mode = "lines", inherit = FALSE)
        p <- p %>% add_trace(x = df$x_label[labels_df$idx], y = ifelse(labels_df$type == "peak", labels_df$price + y_offset, labels_df$price - y_offset),
                             text = labels_df$label, type = "scatter", mode = "text", textposition = ifelse(labels_df$type == "peak", "top center", "bottom center"),
                             textfont = list(size = 14, color = "red", family="Arial Black"), name = "Count", inherit = FALSE, showlegend = FALSE)
      }
    }
    p %>% layout(xaxis = list(type="category", title=""), yaxis = list(type="log", autorange=TRUE), plot_bgcolor = "white")
  })
  
  # 🔍 監査エンジンの物理接続
  EW_Pro_AuditServer("audit_engine", constraints = list(
    path = reactive({ input$main_select }), 
    debug = reactive({ input$debug_mode })
  ))
}

shinyApp(ui, server)