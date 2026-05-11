library(shiny)
library(plotly)

# 実績のある「安定版」作図テンプレートの検証用コード
ui <- fluidPage(
  titlePanel("ElliottWave Pro - Drawing Engine Test (Reference Standard)"),
  sidebarLayout(
    sidebarPanel(
      helpText("1. チャート上のツールバーで 'Draw Line' や 'Pan' を切り替えてください。"),
      helpText("2. 線を引いた後、頂点を掴んで動かせます。"),
      verbatimTextOutput("relayout_data")
    ),
    mainPanel(
      plotlyOutput("test_plot", height = "600px")
    )
  )
)

server <- function(input, output, session) {
  # ダミー価格データ
  df <- data.frame(
    Date = seq(as.POSIXct("2026-05-01"), by="30 min", length.out=50),
    Open = runif(50, 29000, 30000),
    High = runif(50, 30000, 31000),
    Low = runif(50, 28000, 29000),
    Close = runif(50, 29000, 30000)
  )

  output$test_plot <- renderPlotly({
    plot_ly(df, x = ~Date, type="candlestick",
            open=~Open, high=~High, low=~Low, close=~Close) %>%
      layout(
        dragmode = "pan", # 初期状態は「移動」
        xaxis = list(rangeslider = list(visible = FALSE)),
        # 文献に基づいた「安定設定」
        newshape = list(line = list(color = "blue", width = 1)),
        activeshape = list(fillcolor = "rgba(0,0,255,0.1)")
      ) %>%
      config(
        editable = TRUE,
        # Plotly標準の作図ボタンを追加 (これが一番安定する)
        modeBarButtonsToAdd = list(
          "drawline",
          "drawrect",
          "drawcircle",
          "eraseshape"
        ),
        displaylogo = FALSE
      )
  })

  # 描画された結果を受け取る
  output$relayout_data <- renderPrint({
    event_data("plotly_relayout")
  })
}

shinyApp(ui, server)
