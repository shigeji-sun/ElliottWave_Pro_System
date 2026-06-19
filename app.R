# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# (UI部分は変更なしのため、Server内の reactive 部分のみ抜粋して提案)

server <- function(input, output, session) {
  raw_data <- reactive({
    req(input$main_select)
    df <- tryCatch({
      load_data(file.path(DATA_DIR, input$main_select))
    }, error = function(e) {
      # ここで「ピンポイント特定」関数を呼び出す！
      capture_pinpoint_error(e, context = paste("データ供給エンジン:", input$main_select))
      return(NULL)
    })
    return(df)
  })
  
  # 監査ボードサーバーの起動
  EW_Pro_AuditServer("audit_module", NULL)
  
  # ... (その他のPlot処理などは維持)
}