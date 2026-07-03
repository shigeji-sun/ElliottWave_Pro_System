# C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/app.R
# v8.98 [RESTORED: Shiny App Object Return & Path Normalization]

# RStudioのパッケージ自動読込による干渉を抑制
options(shiny.autoload.r = FALSE, warn = -1)

library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# 相対パスによる確実な読み込み
source("R/load_data.R")
source("R/wave_logic.R")

ui <- fluidPage(
  tags$head(tags$style(HTML("body{background:#f8f9fa;font-family:consolas;font-size:11px;} .well{background:#fff;padding:10px; border:1px solid #ccc;}"))),
  titlePanel(tags$b("Elliottwave Pro v8.98 [Physical Integrity Edition]")),
  sidebarLayout(
    sidebarPanel(width = 3,
                 wellPanel(
                   h4("📊 データ供給（時間足）選択"),
                   uiOutput("file_selector_ui"),
                   hr(),
                   radioButtons("draw_mode", "作図/モード", inline=TRUE, choices = c("移動"="zoom","トレンド"="drawline","文字"="text","削除"="delete")),
                   hr(),
                   sliderInput("zz_pct_1", "ZigZag A %", 0.1, 10, 3, 0.1), 
                   actionButton("run", "🚀 解析実行・物理監査", class="btn-primary", style="width:100%; height:45px; font-weight:bold;"),
                   hr(),
                   h4("📈 処理進捗"),
                   uiOutput("progress_text")
                 )
    ),
    mainPanel(width = 9,
              tabsetPanel(
                tabPanel("📈 チャート解析", plotlyOutput("main_plot", height = "750px")),
                tabPanel("🛡️ 監査ボード",
                         h4("📑 物理層 監査ログ"), verbatimTextOutput("audit_log")
                )
              )
    )
  )
)

server <- function(input, output, session) {
  # ファイルリストの昇順ソート取得
  output$file_selector_ui <- renderUI({
    fs <- list.files(pattern="\\.csv$", recursive=TRUE)
    if(length(fs)==0) return(p("CSVが見つかりません"))
    short_names <- basename(fs)
    choices <- setNames(fs, short_names)
    selectInput("file_m", "メインデータを選択", choices = choices[order(short_names)])
  })
  
  # 解析実行
  res_data <- eventReactive(input$run, {
    req(input$file_m)
    df <- load_data(input$file_m)
    if(is.null(df)) return(NULL)
    
    # 指標計算
    zz1 <- TTR::ZigZag(df[,c("High","Low")], change=input$zz_pct_1, percent=TRUE)
    wave_res <- calculate_wave_audit(df, zz1)
    
    list(df = df, zz = zz1, wave = wave_res)
  })
  
  output$main_plot <- renderPlotly({
    res <- res_data(); df <- res$df; req(df)
    
    plot_ly(df, x=~datetime_posix, type="candlestick", open=~open, high=~High, low=~Low, close=~close, name="Main",
            increasing=list(line=list(color="black", width=1), fillcolor="white"),
            decreasing=list(line=list(color="black", width=1), fillcolor="black")) %>%
      add_lines(y=res$zz, name="ZigZag", line=list(color="magenta", width=2)) %>%
      layout(yaxis=list(type="log", title="Price (Log)"), xaxis=list(rangeslider=list(visible=FALSE)))
  })
  
  output$progress_text <- renderUI({
    res <- res_data(); req(res$df)
    HTML(paste0("<span style='color:green;'>表示中: ", nrow(res$df), " 行</span>"))
  })
}

# 最後に必ず app オブジェクトを返す（これで Shiny 画面が起動します）
shinyApp(ui = ui, server = server)