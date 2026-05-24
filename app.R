# app.R (診断レポート適合モデル)
# ==========================================================
# DebugTool8: 診断ツールのエラー指摘をすべて解消する「最終配線版」
# ==========================================================
options(shiny.maxRequestSize = 100 * 1024^2)

library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# 診断ツールがチェックしている主要モジュールをロード
source("R/cache_manager.R")
source("R/load_data.R")
source("R/plotting.R")
source("modules/fileInput_module.R")
source("modules/plot_module.R")
source("modules/oscillator_module.R")
source("modules/debug_module.R")

# --- UI定義 (診断ツールが期待する ID: main_chart, status_ui を採用) ---
ui <- fluidPage(
  titlePanel("DebugTool8 完全配線版"),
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
      uiOutput("status_ui"), # ❌ Orphan Output 'status_ui' を解消するためのUI
      actionButton("run_analysis", "🚀 解析実行", 
                   class = "btn-primary", style = "width: 100%;")
    ),
    mainPanel(
      # ❌ Orphan Output 'main_chart' を解消するため、IDを plot_output から変更
      plotlyOutput("main_chart"), 
      plotlyOutput("osc_output"),
      tableOutput("debug_output")
    )
  )
)

# --- Server定義 (診断ツールとの不整合を解消) ---
server <- function(input, output, session) {
  
  # [解決策1] status_ui の実装 (診断レポートの指摘に対応)
  output$status_ui <- renderUI({
    if (is.null(input[["file_module-file"]])) {
      span("📄 ファイルを待機中...", style="color: gray;")
    } else {
      span("✅ ファイル準備完了", style="color: green; font-weight: bold;")
    }
  })
  
  # [解決策2] データ供給ラインの構築
  # ボタンが押されたときのみ、データを生成
  df_reactive <- fileInputServer("file_module", reactive({
    req(input$run_analysis > 0)
    input$run_analysis
    isolate(input$round_unit)
  }))
  
  # [解決策3] main_chart の実装 (診断レポートの指摘に対応)
  # plotModuleServer 内の出力IDを main_chart に向けるための配線
  output$main_chart <- renderPlotly({
    df <- df_reactive()
    req(df)
    plot_ohlc(df) # R/plotting.R の関数を直接使用
  })
  
  # その他のモジュール (最新の moduleServer 形式で呼び出し)
  oscillatorModuleServer("osc_output", df_reactive, reactive({
    input$run_analysis
    isolate(input$oscillator)
  }))
  
  debugModuleServer("debug_output", df_reactive)
}

shinyApp(ui, server)
