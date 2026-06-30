# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# v8.98 [Final Core: Dual-Candle Overlay, RSI, Audit & Text-Attributes]

options(shiny.autoload.r = FALSE, warn = -1)
library(shiny); library(plotly); library(dplyr); library(lubridate); library(TTR)

source("R/load_data.R"); source("R/wave_logic.R")

ui <- fluidPage(
  tags$head(tags$style(HTML("body{background:#f8f9fa;font-family:Consolas;font-size:12px;} .well{background:#fff;padding:10px; border:1px solid #ccc;}"))),
  titlePanel(tags$b("ElliottWave Pro v8.98")),
  sidebarLayout(
    sidebarPanel(width = 3,
                 wellPanel(
                   div(style="display:flex; gap:4px;", actionButton("home","🏠 HOME",class="btn-info",style="flex:1"), actionButton("undo","↩️ 戻す",class="btn-warning",style="flex:1")),
                   hr(),
                   radioButtons("draw_mode", "作図/モード", inline=T, choices = c("移動"="zoom","トレンド"="drawline","文字"="text","🗑️ 削除"="delete")),
                   fluidRow(
                     column(6, selectInput("l_color","色",choices=c("橙"="#FFA500","赤"="#FF0000","黒"="#000000","青"="#0000FF"))),
                     column(6, selectInput("l_width","太さ",choices=c(1,2,3,5)))
                   ),
                   textInput("t_input","文字スタンプ",value="1"), checkboxInput("t_bold","太字(B)",value=F),
                   hr(),
                   sliderInput("zz_pct_1", "感度A %", 0.1, 10, 3, 0.1), sliderInput("zz_pct_2", "感度B %", 0.1, 10, 1, 0.1),
                   hr(),
                   selectInput("file_m", "メイン (Y1):", choices = NULL),
                   selectInput("file_o", "重ね書き (Y2):", choices = NULL),
                   actionButton("run", "🚀 解析実行・環境同期", class="btn-primary", style="width:100%; height:45px;")
                 )
    ),
    mainPanel(width = 9,
              tabsetPanel(
                tabPanel("📈 チャート解析", plotlyOutput("main_plot", height = "780px")),
                tabPanel("📋 監査ボード", 
                         h4("📊 統合監査レポート"), tableOutput("audit_report"),
                         h4("📂 階層構造図"), verbatimTextOutput("audit_tree"),
                         h4("⚠️ 異常整合性ログ"), tableOutput("audit_log"))
              )
    )
  )
)

server <- function(input, output, session) {
  user_sh <- reactiveVal(if(file.exists("user_drawings.rds")) readRDS("user_drawings.rds") else list())
  user_tx <- reactiveVal(if(file.exists("user_texts.rds")) readRDS("user_texts.rds") else list())
  
  observe({ 
    fs <- list.files(pattern="\\.csv$", recursive=T)
    updateSelectInput(session, "file_m", choices=setNames(fs, basename(fs)))
    updateSelectInput(session, "file_o", choices=setNames(fs, basename(fs)))
  })
  
  res_data <- eventReactive(input$run, {
    req(input$file_m); d1 <- load_data(input$file_m); if(is.null(d1)) return(NULL)
    d1$rsi <- TTR::RSI(d1$Close, n=14)
    zz1 <- TTR::ZigZag(d1[,c("High","Low")], change=input$zz_pct_1, percent=T); zz2 <- TTR::ZigZag(d1[,c("High","Low")], change=input$zz_pct_2, percent=T)
    d1$zz1 <- zz1; d1$zz2 <- zz2; wave_res <- calculate_elliott_analysis(d1, zz1)
    
    # 指示済みのローソク足複数同時表示（重ね書き）
    if(input$file_o != "") {
      d2 <- load_data(input$file_o)
      if(!is.null(d2)) d1 <- d1 %>% dplyr::left_join(d2 %>% dplyr::select(datetime_posix, O2=Open, H2=High, L2=Low, C2=Close), by="datetime_posix")
    }
    list(df = d1, wave = wave_res, audit = generate_audit_data(d1))
  })
  
  output$main_plot <- renderPlotly({
    res <- res_data(); df <- res$df; req(df)
    # メイン（黒枠）
    p <- plot_ly(df, x=~datetime_posix, type="candlestick", open=~Open, high=~High, low=~Low, close=~Close, name="Main",
                 increasing=list(line=list(color="black", width=1), fillcolor="white"),
                 decreasing=list(line=list(color="black", width=1), fillcolor="black"))
    # 重ね書き（赤枠）
    if("O2" %in% names(df)) {
      p <- p %>% add_trace(open=~O2, high=~H2, low=~L2, close=~C2, type="candlestick", yaxis="y2", name="Overlay",
                           increasing=list(line=list(color="red", width=1), fillcolor="rgba(255,0,0,0.1)"),
                           decreasing=list(line=list(color="red", width=1), fillcolor="rgba(255,0,0,0.1)"))
    }
    p <- p %>% add_lines(y=~zz1, name="ZZ-A", line=list(color="magenta", width=2)) %>%
      add_lines(y=~zz2, name="ZZ-B", line=list(color="cyan", width=1, dash="dot"))
    if(!is.null(res$wave)) p <- p %>% add_text(x=df$datetime_posix[res$wave$idx], y=res$wave$price, text=res$wave$label, font=list(color="blue", size=10, weight="bold"))
    if(length(user_tx()) > 0) for(t in user_tx()) p <- p %>% add_annotations(x=t$x, y=t$y, text=t$text, showarrow=F, font=list(color=t$color, size=t$size, weight=if(t$bold) "bold" else "normal"))
    
    p_rsi <- plot_ly(df, x=~datetime_posix, y=~rsi, type="scatter", mode="lines", name="RSI", line=list(color="purple")) %>% layout(yaxis=list(title="RSI", range=c(0,100)))
    subplot(p, p_rsi, nrows=2, heights=c(0.7, 0.3), shareX=TRUE) %>% 
      layout(source="EW_V8.98", shapes=user_sh(), dragmode=input$draw_mode, yaxis=list(type="log"), yaxis2=list(overlaying="y", side="right", showgrid=F), xaxis=list(rangeslider=list(visible=F))) %>% 
      event_register("plotly_relayout") %>% event_register("plotly_click")
  })
  
  output$audit_report <- renderTable({ res_data()$audit$report }); output$audit_tree <- renderPrint({ cat(res_data()$audit$tree) }); output$audit_log <- renderTable({ res_data()$audit$logs })
  
  observe({
    ed <- event_data("plotly_relayout", source="EW_V8.98")
    if(!is.null(ed) && "shapes" %in% names(ed)) { user_sh(ed$shapes); saveRDS(ed$shapes, "user_drawings.rds") }
    clk <- event_data("plotly_click", source="EW_V8.98")
    if(!is.null(clk) && input$draw_mode == "text") {
      nt <- list(x=clk$x, y=clk$y, text=input$t_input, color=input$l_color, size=as.numeric(input$l_width)*10, bold=input$t_bold)
      curr <- user_tx(); curr[[length(curr)+1]] <- nt; user_tx(curr); saveRDS(curr, "user_texts.rds")
    }
  })
  observeEvent(input$home, { session$reload() })
}
shinyApp(ui, server)