# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# v8.25 - 資産保護・MTF統合・全機能配線版

# 0. 環境設定（多重ロード防止）
options(shiny.autoload.r = FALSE)
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)

# 1. 解析ロジック読込（load_data.R の高度なパース機能を活用）
if (file.exists("R/load_data.R")) source("R/load_data.R")

# -------------------------------------------------------------------------
# UI (全ての監査・解析機能を維持した高度なインタフェース)
# -------------------------------------------------------------------------

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #f8f9fa; font-family: 'Consolas', 'MS Gothic', monospace; }
    .well { background-color: #ffffff; border-radius: 4px; border: 1px solid #dee2e6; padding: 10px; }
    .audit-card { border-left: 5px solid #212529; padding: 15px; margin-bottom: 20px; background: #fff; box-shadow: 0 2px 5px rgba(0,0,0,0.05); }
    .status-pass { color: #28a745; font-weight: bold; }
  "))),
  
  titlePanel(tags$div(
    tags$span(style="color: #212529; font-weight: bold;", "ElliottWave Pro System"),
    tags$small(style="color: #6c757d; font-size: 0.55em; margin-left: 10px;", "v8.25 [Professional Integrated]")
  )),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      wellPanel(
        div(style="font-weight:bold; margin-bottom:5px;", "📊 データ供給 / MTF統合"),
        uiOutput("file_selector_main_ui"),
        uiOutput("file_selector_sub_ui"),
        dateRangeInput("period_select", "解析期間", start = "2021-01-04", end = "2021-01-10", language = "ja"),
        hr(),
        div(style="font-weight:bold; margin-bottom:5px;", "🎨 描画ツール・スケーリング"),
        radioButtons("draw_mode", NULL,
                     choices = c("ズーム"="zoom", "ライン"="drawline", "長方形"="drawrect", "文字"="text", "消しゴム"="eraseshape"),
                     selected = "zoom", inline = TRUE),
        sliderInput("y_zoom", "垂直スケーリング (log値調整)", min = 0, max = 500, value = 100),
        textInput("text_input", "スタンプ文字", value = "1"),
        hr(),
        actionButton("run", "🚀 解析実行・環境同期", class = "btn-primary", width = "100%")
      )
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("📈 チャート", 
                 div(style = "width: 100%; border: 1px solid #dee2e6; background: white; margin-top: 10px;",
                     plotlyOutput("chart", height = "750px")
                 )
        ),
        tabPanel("🛡️ 監査ボード",
                 br(),
                 uiOutput("audit_report_ui")
        )
      )
    )
  )
)

# -------------------------------------------------------------------------
# Server (資産保護とイベント同期の核心)
# -------------------------------------------------------------------------

server <- function(input, output, session) {
  
  # 以前から作成完了していた描画永続化機能の復元
  user_shapes <- reactiveVal(if(file.exists("user_drawings.rds")) readRDS("user_drawings.rds") else list())
  user_texts <- reactiveVal(if(file.exists("user_texts.rds")) readRDS("user_texts.rds") else list())
  
  output$file_selector_main_ui <- renderUI({
    files <- list.files(pattern = "\\.csv$", recursive = TRUE)
    selectInput("file_select", "メイン(下位足):", choices = setNames(files, basename(files)))
  })
  
  output$file_selector_sub_ui <- renderUI({
    files <- list.files(pattern = "\\.csv$", recursive = TRUE)
    selectInput("file_select_sub", "重畳(上位足):", choices = setNames(files, basename(files)))
  })
  
  # 高精度解析エンジン
  results <- eventReactive(input$run, {
    req(input$file_select, input$file_select_sub)
    
    # メインデータロード
    df_m <- load_data(input$file_select)
    df_v <- df_m[as.Date(df_m$datetime_posix) >= input$period_select[1] & 
                   as.Date(df_m$datetime_posix) <= input$period_select[2], ]
    df_v$x_label <- format(df_v$datetime_posix, "%m/%d %H:%M")
    
    # 上位足データの同期
    df_s <- load_data(input$file_select_sub)
    df_s_v <- df_s[as.Date(df_s$datetime_posix) >= input$period_select[1] & 
                     as.Date(df_s$datetime_posix) <= input$period_select[2], ]
    
    # 上位足ZigZag計算 (1枚のチャートに重ねるための準備)
    zz_s <- TTR::ZigZag(df_s_v[, c("High", "Low")], change = 1, percent = TRUE)
    sub_zz_df <- data.frame(time = df_s_v$datetime_posix, zz = zz_s)
    
    list(main = df_v, sub_zz = sub_zz_df)
  })
  
  output$chart <- renderPlotly({
    res <- results(); req(res$main)
    df_v <- res$main
    
    # スケーリングロジックの再構築
    y_min <- min(df_v$Low); y_max <- max(df_v$High)
    pad <- (y_max - y_min) * (input$y_zoom / 1000)
    
    SOURCE_ID <- "ACTIVE_INTEGRATED_CORE"
    
    p <- plot_ly(df_v, x = ~x_label, type = "candlestick", source = SOURCE_ID,
                 open = ~Open, high = ~High, low = ~Low, close = ~Close,
                 increasing = list(line = list(color = "black")),
                 decreasing = list(line = list(color = "black"), fillcolor = "red")) %>%
      layout(
        yaxis = list(type = "log", title = "", range = log10(c(y_min - pad, y_max + pad)), gridcolor = "#f0f0f0"),
        xaxis = list(type = "category", title = "", rangeslider = list(visible = FALSE)),
        shapes = user_shapes(),
        annotations = user_texts(),
        dragmode = if(input$draw_mode == "text") "select" else input$draw_mode,
        newshape = list(line = list(color = "orange", width = 2))
      )
    
    # MTF重畳表示（上位足ZigZagを主軸のx_labelに同期させて描写）
    if(!is.null(res$sub_zz)) {
      # 時間軸の重なりを解決
      sub_data <- res$sub_zz
      sub_data$x_label <- format(sub_data$time, "%m/%d %H:%M")
      p <- p %>% add_lines(x = sub_data$x_label, y = sub_data$zz, 
                           line = list(color = "magenta", width = 2), 
                           name = "上位足ZigZag", inherit = FALSE)
    }
    
    # イベント登録（match.argエラーの回避）
    p <- event_register(p, "plotly_click")
    p <- event_register(p, "plotly_relayout")
    
    p %>% config(modeBarButtonsToAdd = list("drawline", "drawrect", "eraseshape"), displaylogo = FALSE)
  })
  
  # 以前から完成していた永続化・同期ロジックの再配線
  observeEvent(event_data("plotly_relayout", source = "ACTIVE_INTEGRATED_CORE"), {
    ed <- event_data("plotly_relayout", source = "ACTIVE_INTEGRATED_CORE")
    if (!is.null(ed) && "shapes" %in% names(ed)) {
      user_shapes(ed$shapes)
      saveRDS(ed$shapes, "user_drawings.rds")
    }
  })
  
  observeEvent(event_data("plotly_click", source = "ACTIVE_INTEGRATED_CORE"), {
    if(input$draw_mode == "text") {
      cl <- event_data("plotly_click", source = "ACTIVE_INTEGRATED_CORE")
      new_t <- list(x = cl$x, y = cl$y, text = input$text_input, showarrow = FALSE, 
                    font = list(color = "orange", size = 16))
      updated <- c(user_texts(), list(new_t))
      user_texts(updated)
      saveRDS(updated, "user_texts.rds")
    }
  })
  
  # 監査ボード（資産ツリー機能を維持）
  output$audit_report_ui <- renderUI({
    res <- results()
    div(class = "audit-card",
        h4("ElliottWave Pro 統合監査レポート (v8.25)"),
        p("メイン供給源: ", input$file_select, class="status-pass"),
        p("上位足同期: ", input$file_select_sub, class="status-pass"),
        p("描画オブジェクト: ", length(user_shapes()), "件保存済み")
    )
  })
}

shinyApp(ui, server)