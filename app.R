# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# 外部ソースの読込（監査・データ供給・波動ロジック）
source("R/audit.R", local = TRUE)
source("R/load_data.R", local = TRUE)
source("R/wave_logic.R", local = TRUE)

# --- UI定義 ---
ui <- fluidPage(
  titlePanel("ElliottWave Pro System v8.0"),
  sidebarLayout(
    sidebarPanel(
      # 第3層：データ読込設定
      wellPanel(
        h4("📊 データ供給設定"),
        selectInput("main_select", "データ選択", list.files("data", pattern="\\.csv$")),
        uiOutput("date_picker_ui"),
        numericInput("num_bars", "表示本数", 100, min = 50, max = 500, step = 10),
        checkboxInput("debug_mode", "詳細監査モード (ブラウザ起動)", FALSE)
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("📈 チャート", 
                 withSpinner(plotlyOutput("mtf_plot", height = "700px"))),
        tabPanel("🛡️ 監査ボード", 
                 EW_Pro_AuditUI("audit_module"))
      )
    )
  )
)

# --- Server定義 ---
server <- function(input, output, session) {
  
  # 1. リアクティブ・データ供給エンジン（防波堤付）
  raw_data <- reactive({
    req(input$main_select)
    df <- tryCatch({
      load_data(file.path("data", input$main_select), debug_mode = input$debug_mode)
    }, error = function(e) {
      message("❌ [DATA ERROR] ", e$message)
      return(NULL)
    })
    return(df)
  })
  
  # 2. 期間選定UIの動的生成（防波堤付）
  output$date_picker_ui <- renderUI({
    df <- raw_data()
    if (is.null(df)) return(helpText("⚠️ 供給不備：設定不可"))
    
    dt <- df$datetime_posix[1]
    tagList(
      dateInput("start_date", "開始基準日", value = as.Date(dt)),
      selectInput("start_hour", "時", choices = sprintf("%02d", 0:23), selected = format(dt, "%H"))
    )
  })
  
  # 3. チャート描画エンジン
  output$mtf_plot <- renderPlotly({
    df_raw <- raw_data(); req(df_raw)
    
    # タイムスライス処理
    start_ts <- as.POSIXct(paste(input$start_date, input$start_hour), format="%Y-%m-%d %H", tz="Asia/Tokyo")
    start_idx <- which.min(abs(df_raw$datetime_posix - start_ts))
    df <- df_raw[start_idx:min(nrow(df_raw), start_idx + input$num_bars - 1), ]
    
    # ZigZagと波動ラベルの計算
    zz <- TTR::ZigZag(df[, c("High", "Low")], change = 1, percent = FALSE)
    labels_df <- calculate_elliott_labels(df, zz)
    
    # Plotlyによる描画
    p <- plot_ly(df, x = ~datetime_posix, type = "candlestick",
                 open = ~Open, close = ~Close, high = ~High, low = ~Low,
                 increasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)"),
                 decreasing = list(line = list(color = "black", width = 1), fillcolor = "rgba(0,0,0,0)")) %>%
      layout(xaxis = list(rangeslider = list(visible = FALSE), title = ""),
             yaxis = list(title = "Price", tickformat = ".2f"))
    
    # 波動ラベルの重畳
    if (!is.null(labels_df)) {
      p <- p %>% add_text(x = labels_df$idx, y = labels_df$price, text = labels_df$label,
                          textposition = "top center", showlegend = FALSE)
    }
    p
  })
  
  # 4. 監査モジュールの起動（制約条件の受け渡し）
  constraints <- list(
    path = reactive({ file.path("data", input$main_select) }),
    debug = reactive({ input$debug_mode })
  )
  EW_Pro_AuditServer("audit_module", constraints)
}

# 起動
shinyApp(ui, server)