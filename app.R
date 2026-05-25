# app.R (掃除済み・一貫性強化モデル)
# ==========================================================
# 掃除後の世界: 唯一の司令塔として、絶対パスで各部品を確実に繋ぐ
# ==========================================================

# 1. 基準となるディレクトリを確定 (一貫性の土台)
base_dir <- getwd()

# 共通設定
options(shiny.maxRequestSize = 100 * 1024^2)

library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# 2. 部品の読み込み (すべて base_dir を起点とした絶対パスに統一)
source(file.path(base_dir, "R", "cache_manager.R"))
source(file.path(base_dir, "R", "load_data.R"))
source(file.path(base_dir, "R", "plotting.R"))
source(file.path(base_dir, "modules", "fileInput_module.R"))
source(file.path(base_dir, "modules", "plot_module.R"))
source(file.path(base_dir, "modules", "oscillator_module.R"))
source(file.path(base_dir, "modules", "debug_module.R"))

# --- UI定義 ---
ui <- fluidPage(
  titlePanel("ElliottWave Pro - Clean System v1.0"),
  sidebarLayout(
    sidebarPanel(
      fileInputUI("file_module"),
      selectInput("round_unit", "丸め単位", 
                  choices=c("なし","1 min","5 min","15 min","30 min","45 min","60 min"), 
                  selected="30 min"),
      checkboxGroupInput("oscillator", "オシレータ", 
                         choices=c("RSI","MACD","Stochastic","CCI","Williams %R"), 
                         selected=c("RSI")),
      hr(),
      uiOutput("status_ui"),
      actionButton("run_analysis", "🚀 解析実行", 
                   class = "btn-primary", style = "width: 100%;")
    ),
    mainPanel(
      plotlyOutput("main_chart"), 
      plotlyOutput("osc_output"),
      tableOutput("debug_output")
    )
  )
)

# --- Server定義 ---
server <- function(input, output, session) {
  
  # ステータス表示 (IDアクセスを統一規格に固定)
  output[["status_ui"]] <- renderUI({
    target_file <- input[["file_module-file"]]
    if (is.null(target_file)) {
      span("📄 ファイルを待機中...", style="color: gray;")
    } else {
      span("✅ ファイル準備完了", style="color: green; font-weight: bold;")
    }
  })
  
  # データ供給ライン (一貫性のある reactive 形式)
  df_reactive <- fileInputServer("file_module", reactive({
    req(input[["run_analysis"]] > 0)
    input[["run_analysis"]]
    isolate(input[["round_unit"]])
  }))
  
  # チャート出力
  output[["main_chart"]] <- renderPlotly({
    df <- df_reactive()
    req(df)
    plot_ohlc(df)
  })
  
  # オシレータ
  oscillatorModuleServer("osc_output", df_reactive, reactive({
    input[["run_analysis"]]
    isolate(input[["oscillator"]])
  }))
  
  # デバッグ情報
  debugModuleServer("debug_output", df_reactive)
}

shinyApp(ui, server)
