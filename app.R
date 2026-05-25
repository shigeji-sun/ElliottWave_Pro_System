# app.R (高速・直読 MTF モデル)
# ==========================================================
# [一貫性] 1分足からの計算を排除し、用意されたファイルを直接読み込む
# [高速化] CSV -> RDS 変換後は、瞬時にデータが蘇る
# ==========================================================
base_dir <- getwd()
options(shiny.maxRequestSize = 100 * 1024^2)

library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

source(file.path(base_dir, "R", "load_data.R"))
source(file.path(base_dir, "modules", "EW_Pro_DebugModule_v2.R"))

# ファイルリスト (1min, 5min 等、用意されたCSVを論理的に整列)
full_paths <- list.files(pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
if(length(full_paths) > 0) {
  # ファイル名(15min.csv等)を取得
  short_names <- basename(full_paths)
  # 数字の大きさを抽出して「論理的」に並べ替える (1 -> 5 -> 15...)
  sort_idx <- order(as.numeric(gsub("[^0-9]", "", short_names)))
  all_csv_files <- gsub("\\\\", "/", full_paths[sort_idx])
  file_choices <- setNames(all_csv_files, short_names[sort_idx])
} else {
  file_choices <- c("CSVが見つかりません" = "")
}

ui <- fluidPage(
  titlePanel("ElliottWave Pro - Fast Direct MTF"),
  sidebarLayout(
    sidebarPanel(
      h4("📉 下位足 (Lower)"),
      selectInput("lower_select", "データ選択", choices = file_choices),
      hr(),
      h4("📈 上位足 (Higher)"),
      selectInput("higher_select", "データ選択", 
                  choices = file_choices, 
                  selected = if(length(file_choices)>1) file_choices[2] else file_choices[1]),
      hr(),
      checkboxGroupInput("tools", "表示オプション", 
                         choices=c("ZigZag", "Fibonacci", "RSI"), 
                         selected=c("ZigZag", "Fibonacci")),
      actionButton("run", "🚀 解析実行", class = "btn-primary", style = "width: 100%;")
    ),
    mainPanel(
      plotlyOutput("mtf_plot", height = "700px"),
      hr(),
      EW_Pro_DebugUI("audit_log")
    )
  )
)

server <- function(input, output, session) {
  
  # 解析データの取得
  data_res <- eventReactive(input$run, {
    req(input$lower_select, input$higher_select)
    # 計算せず、そのまま読み込む
    list(l = load_data(input$lower_select), h = load_data(input$higher_select))
  })
  
  output$mtf_plot <- renderPlotly({
    res <- data_res()
    req(res$l, res$h)
    
    # --- 描画ロジックの定義 ---
    create_chart <- function(df, label, color) {
      p <- plot_ly(df, x = ~datetime, type="candlestick", 
                    open=~Open, high=~High, low=~Low, close=~Close, name=paste(label, "ロウソク"))
      
      # ZigZag (カウント付)
      if("ZigZag" %in% input$tools) {
        zz <- TTR::ZigZag(df[,c("High","Low")], change=2, percent=T)
        p <- p %>% add_lines(y = zz, name=paste(label, "ZigZag"), line=list(color=color, width=2))
        pk <- which(!is.na(zz) & (zz != lag(zz, default=0)))
        if(length(pk)>0) p <- p %>% add_text(x=df$datetime[pk], y=zz[pk], text=seq_along(pk), textposition="top", name=paste(label, "Count"))
      }
      
      # Fibonacci
      if("Fibonacci" %in% input$tools) {
        h <- max(df$High, na.rm=T); l <- min(df$Low, na.rm=T); r <- h - l
        for(lvl in c(0, 0.382, 0.5, 0.618, 1)) {
          y_val <- l + r * lvl
          p <- p %>% add_segments(x=min(df$datetime), x1=max(df$datetime), y=y_val, y1=y_val, 
                                  name=paste(label, "Fib", lvl*100, "%"), line=list(color="gray", dash="dot"))
        }
      }
      return(p)
    }

    p1 <- create_chart(res$l, "下位足", "blue")
    p2 <- create_chart(res$h, "上位足", "red")
    
    plots <- list(p1, p2)
    
    # RSI (別軸/別行)
    if("RSI" %in% input$tools) {
      p1_rsi <- plot_ly(res$l, x = ~datetime, y = ~TTR::RSI(Close), type="scatter", mode="lines", name="下位RSI", line=list(color="blue")) %>% layout(yaxis=list(title="RSI"))
      p2_rsi <- plot_ly(res$h, x = ~datetime, y = ~TTR::RSI(Close), type="scatter", mode="lines", name="上位RSI", line=list(color="red")) %>% layout(yaxis=list(title="RSI"))
      plots <- c(plots, list(p1_rsi, p2_rsi))
    }
    
    subplot(plots, nrows = length(plots)/2, shareX = TRUE, titleY = TRUE) %>%
      layout(legend = list(orientation = "h", x = 0, y = 1.1))
  })
  
  observeEvent(input$run, {
    EW_Pro_DebugServer("audit_log", data_res()$l)
  })
}

shinyApp(ui, server)
