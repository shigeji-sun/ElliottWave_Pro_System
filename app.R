# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# v8.73 [UI Integrity Fix: Full Width, Vertical, Arrow, Parallel & Text-Attr]
# 【 ElliottWave Pro v8.73 - UI視認性改善 ＆ 作図ツール完全統合版 】
# 1. 主な改善点
# サイドバー幅の拡張: width = 3 から width = 4 へ広げ、表示崩れを防止。
# ナビゲーションの最適化: ボタンが重ならないよう、Flexboxによる均等配置を採用。
# 作図モードの整理: 「平行線」「鉛直線」「矢印」を独立させ、日本語表示を維持。
# 文字入力属性の統合: 「色・太さ・字体」を一列に並べず、確実に読み取れる幅を確保。
# 2. app.R 完全コード提案
# メインの「単黒・中空ローソク足」に、比較用の「赤枠・半透明ローソク足」を重ね、RSIも2本同時に重ねて表示する物理実装です。
# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# v8.84 [The Final Integration: Dual-ZZ, Text-Attr, Overlay & Asset Restore]

options(shiny.autoload.r = FALSE, warn = -1)
library(shiny); library(plotly); library(dplyr); library(lubridate); library(TTR)
source("R/load_data.R"); source("R/wave_logic.R")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #f8f9fa; font-family: 'Consolas', monospace; font-size: 13px; }
    .well { background-color: #ffffff; padding: 12px; border: 1px solid #ccc; }
    .sidebar-title { font-weight:bold; color:#2c3e50; border-bottom:2px solid #3498db; margin-bottom:8px; }
    .nav-group { display: flex; gap: 4px; margin-bottom: 10px; }
  "))),
  
  titlePanel(tags$div(tags$b("ElliottWave Pro"), tags$small("v8.84 [Full Logic Execution]"))),
  
  sidebarLayout(
    sidebarPanel(width = 4,
                 wellPanel(
                   div(class="sidebar-title", "📊 ナビゲーション"),
                   div(class="nav-group", actionButton("home","🏠 HOME",class="btn-info",style="flex:1"), actionButton("undo","↩️ 戻す",class="btn-warning",style="flex:1")),
                   hr(),
                   div(class="sidebar-title", "🎨 作図ツールモード"),
                   radioButtons("draw_mode", NULL, inline=T, choices = c("移動"="zoom","トレンド"="drawline","平行線"="drawparallel","鉛直線"="drawvline","矢印"="drawarrow","長方形"="drawrect","文字"="text","🗑️ 削除"="delete")),
                   hr(),
                   div(class="sidebar-title", "🖋️ 属性選択 (線・文字)"),
                   fluidRow(
                     column(4, selectInput("l_color","色",choices=c("橙"="#FFA500","赤"="#FF0000","黒"="#000000","青"="#0000FF"), selected="#FFA500")),
                     column(4, selectInput("l_width","太さ",choices=c(1,2,3,5), selected=1)),
                     column(4, selectInput("f_family","字体",choices=c("標準"="Arial","等幅"="monospace")))
                   ),
                   textInput("t_input","入力文字",value="1"), checkboxInput("t_bold","太字(B)",value=F),
                   hr(),
                   div(class="sidebar-title", "📈 ZigZag複数表示 (オシレーター的)"),
                   sliderInput("zz_pct_1", "感度A (太線) %", min=0.1, max=10, value=3.0, step=0.1),
                   sliderInput("zz_pct_2", "感度B (細線) %", min=0.1, max=10, value=1.0, step=0.1),
                   hr(),
                   div(class="sidebar-title", "📐 重ね書き ＆ 解析実行"),
                   selectInput("file_m","メイン (Y1):",choices=NULL), selectInput("file_o","比較 (Y2 重ね書き):",choices=NULL),
                   actionButton("run","🚀 解析実行・環境同期",class="btn-primary",style="width:100%; font-weight:bold; height:45px;"),
                   br(), br(),
                   actionButton("clear","🗑️ 全作図を物理消去",class="btn-danger btn-sm",style="width:100%")
                 )
    ),
    mainPanel(width = 8, plotlyOutput("main_plot", height = "800px"))
  )
)

server <- function(input, output, session) {
  # 資産の自動復旧
  user_sh <- reactiveVal(if(file.exists("user_drawings.rds")) readRDS("user_drawings.rds") else list())
  user_tx <- reactiveVal(if(file.exists("user_texts.rds")) readRDS("user_texts.rds") else list())
  
  observe({ fs <- list.files(pattern="\\.csv$", recursive=T); updateSelectInput(session,"file_m",choices=setNames(fs,basename(fs))); updateSelectInput(session,"file_o",choices=setNames(fs,basename(fs))) })
  
  res_data <- eventReactive(input$run, {
    req(input$file_m, input$file_o)
    d1 <- load_data(input$file_m); d2 <- load_data(input$file_o)
    # 感度の異なる2つのZigZag
    zz1 <- TTR::ZigZag(d1[,c("High","Low")], change=input$zz_pct_1, percent=T)
    zz2 <- TTR::ZigZag(d1[,c("High","Low")], change=input$zz_pct_2, percent=T)
    d1$zz1 <- zz1; d1$zz2 <- zz2
    # 解析結果に伴う波動ラベル
    wave_res <- calculate_elliott_analysis(d1, zz1)
    merged <- d1 %>% left_join(d2 %>% select(datetime_posix,O2=Open,H2=High,L2=Low,C2=Close), by="datetime_posix")
    list(df = merged, wave = wave_res)
  })
  
  output$main_plot <- renderPlotly({
    res <- res_data(); df <- res$df; req(df)
    p <- plot_ly(df, x=~datetime_posix, type="candlestick", open=~Open, high=~High, low=~Low, close=~Close, name="Main") %>%
      add_trace(open=~O2, high=~H2, low=~L2, close=~C2, type="candlestick", yaxis="y2", name="Overlay",
                increasing=list(line=list(color="red",width=1),fillcolor="rgba(255,0,0,0.05)"),
                decreasing=list(line=list(color="red",width=1),fillcolor="rgba(255,0,0,0.05)"))
    
    # 複数ZigZagライン
    p <- p %>% add_lines(y=~zz1, name="ZZ-A", line=list(color="magenta", width=2), connectgaps=T) %>%
      add_lines(y=~zz2, name="ZZ-B", line=list(color="cyan", width=1, dash="dot"), connectgaps=T)
    
    # 解析結果に伴う論理ラベル
    if(!is.null(res$wave)) {
      w <- res$wave
      p <- p %>% add_text(x=df$datetime_posix[w$idx], y=w$price, text=w$label, textposition="top center", font=list(color="blue", size=14, weight="bold"), name="Audit Labels")
    }
    
    # 保存済み文字スタンプ
    if(length(user_tx()) > 0) {
      for(t in user_tx()) p <- p %>% add_annotations(x=t$x, y=t$y, text=t$text, showarrow=F, font=list(color=t$color, size=t$size, family=t$family, weight=if(t$bold) "bold" else "normal"))
    }
    
    p %>% layout(source="EW_V884", shapes=user_sh(), dragmode=input$draw_mode, yaxis2=list(overlaying="y", side="right", showgrid=F), xaxis=list(rangeslider=list(visible=F))) %>% 
      event_register("plotly_relayout") %>% event_register("plotly_click")
  })
  
  # 作図イベント・個別削除ロジック
  observe({
    ed_re <- event_data("plotly_relayout", source="EW_V884")
    if(!is.null(ed_re) && "shapes" %in% names(ed_re)) {
      new_sh <- ed_re$shapes; last_idx <- length(new_sh); last_s <- new_sh[[last_idx]]
      if(input$draw_mode == "drawvline") { last_s$yref="paper"; last_s$y0=0; last_s$y1=1; new_sh[[last_idx]] <- last_s }
      if(input$draw_mode == "drawarrow") { last_s$line$arrowhead=2; new_sh[[last_idx]] <- last_s }
      if(input$draw_mode == "drawparallel") { p_l <- last_s; p_l$y0=last_s$y0*0.98; p_l$y1=last_s$y1*0.98; new_sh[[last_idx+1]] <- p_l }
      user_sh(new_sh); saveRDS(new_sh, "user_drawings.rds")
    }
    
    clk <- event_data("plotly_click", source="EW_V884")
    if(!is.null(clk) && input$draw_mode == "delete") {
      sh <- user_sh(); if(length(sh)>0) { ds <- sapply(sh, function(s) sqrt((as.numeric(s$x0)-as.numeric(clk$x))^2 + (as.numeric(s$y0)-as.numeric(clk$y))^2)); if(min(ds,na.rm=T)<1) { sh <- sh[-which.min(ds)]; user_sh(sh); saveRDS(sh, "user_drawings.rds") }}
      tx <- user_tx(); if(length(tx)>0) { ds_t <- sapply(tx, function(t) sqrt((as.numeric(t$x)-as.numeric(clk$x))^2 + (as.numeric(t$y)-as.numeric(clk$y))^2)); if(min(ds_t,na.rm=T)<1) { tx <- tx[-which.min(ds_t)]; user_tx(tx); saveRDS(tx, "user_texts.rds") }}
    }
    
    if(!is.null(clk) && input$draw_mode == "text") {
      nt <- list(x=clk$x, y=clk$y, text=input$t_input, color=input$l_color, family=input$f_family, size=as.numeric(input$l_width)*12, bold=input$t_bold)
      curr <- user_tx(); curr[[length(curr)+1]] <- nt; user_tx(curr); saveRDS(curr, "user_texts.rds")
    }
  })
  
  observeEvent(input$clear, { user_sh(list()); user_tx(list()); if(file.exists("user_drawings.rds")) file.remove("user_drawings.rds"); if(file.exists("user_texts.rds")) file.remove("user_texts.rds"); session$reload() })
  observeEvent(input$undo, { s <- user_sh(); if(length(s)>0) { s <- s[-length(s)]; user_sh(s); saveRDS(s, "user_drawings.rds") } })
  observeEvent(input$home, { session$reload() })
}

shinyApp(ui, server)