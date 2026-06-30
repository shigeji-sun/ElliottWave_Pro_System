# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# v8.93 [Final Audit: Explicit Namespaces & No Suppression]

options(shiny.autoload.r = FALSE, warn = -1)
library(shiny); library(plotly); library(dplyr); library(TTR)

# 物理ソースの安全なロード
if(file.exists("R/load_data.R")) source("R/load_data.R")
if(file.exists("R/wave_logic.R")) source("R/wave_logic.R")

ui <- shiny::fluidPage(
  shiny::tags$head(shiny::tags$style(shiny::HTML("body{background:#f8f9fa;font-family:Consolas;font-size:12px;} .well{background:#fff; border:1px solid #ccc;}"))),
  shiny::titlePanel(shiny::tags$b("ElliottWave Pro v8.93 [Pure Scoped]")),
  shiny::sidebarLayout(
    shiny::sidebarPanel(width = 3,
                        shiny::wellPanel(
                          shiny::actionButton("home","🏠 HOME",class="btn-info",style="width:100%"),
                          shiny::hr(),
                          shiny::radioButtons("draw_mode", "作図", inline=TRUE, choices = c("移動"="zoom","トレンド"="drawline","文字"="text","🗑️ 削除"="delete")),
                          shiny::selectInput("l_color","色",choices=c("橙"="#FFA500","赤"="#FF0000","黒"="#000000")),
                          shiny::sliderInput("zz_pct_1", "感度 %", 0.1, 10, 3, 0.1),
                          shiny::selectInput("file_m","銘柄:",choices=NULL),
                          shiny::actionButton("run","🚀 解析実行",class="btn-primary",style="width:100%")
                        )
    ),
    shiny::mainPanel(width = 9,
                     shiny::tabsetPanel(
                       shiny::tabPanel("📈 解析チャート", plotly::plotlyOutput("main_plot", height = "750px")),
                       shiny::tabPanel("📋 監査ボード", shiny::tableOutput("audit_report"), shiny::verbatimTextOutput("audit_tree"))
                     )
    )
  )
)

server <- function(input, output, session) {
  user_sh <- shiny::reactiveVal(list())
  shiny::observe({ 
    fs <- list.files(pattern="\\.csv$", recursive=TRUE)
    shiny::updateSelectInput(session, "file_m", choices = setNames(fs, basename(fs))) 
  })
  
  res_data <- shiny::eventReactive(input$run, {
    shiny::req(input$file_m)
    d1 <- load_data(input$file_m)
    d1$rsi <- TTR::RSI(d1$Close, n = 14)
    zz1 <- TTR::ZigZag(d1[, c("High", "Low")], change = input$zz_pct_1, percent = TRUE)
    d1$zz1 <- zz1
    wave_res <- calculate_elliott_analysis(d1, zz1)
    list(df = d1, wave = wave_res, audit = generate_audit_data(d1))
  })
  
  output$main_plot <- plotly::renderPlotly({
    res <- res_data(); df <- res$df; shiny::req(df)
    p <- plotly::plot_ly(df, x = ~datetime_posix, type = "candlestick", open = ~Open, high = ~High, low = ~Low, close = ~Close, name = "価格") %>%
      plotly::add_lines(y = ~zz1, name = "ZigZag", line = list(color = "magenta"))
    
    if(!is.null(res$wave)) {
      p <- p %>% plotly::add_text(x = df$datetime_posix[res$wave$idx], y = res$wave$price, text = res$wave$label, font = list(color = "blue", size = 10, weight = "bold"))
    }
    
    p_rsi <- plotly::plot_ly(df, x = ~datetime_posix, y = ~rsi, type = "scatter", mode = "lines", name = "RSI")
    plotly::subplot(p, p_rsi, nrows = 2, heights = c(0.7, 0.3), shareX = TRUE) %>%
      plotly::layout(source = "EW_V8.93", shapes = user_sh(), dragmode = input$draw_mode, xaxis = list(rangeslider = list(visible = FALSE))) %>%
      plotly::event_register("plotly_relayout")
  })
  
  output$audit_report <- shiny::renderTable({ res_data()$audit$report })
  output$audit_tree <- shiny::renderPrint({ cat(res_data()$audit$hierarchy) })
  
  shiny::observe({
    ed <- plotly::event_data("plotly_relayout", source = "EW_V8.93")
    if(!is.null(ed) && "shapes" %in% names(ed)) user_sh(ed$shapes)
  })
  shiny::observeEvent(input$home, { session$reload() })
}

shinyApp(ui, server)