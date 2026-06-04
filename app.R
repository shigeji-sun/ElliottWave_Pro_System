# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R
# ==============================================================================
# ElliottWave Pro System v8.0：多重防御・統合監査マップ
# ==============================================================================
# 【第1層：基盤監査 (Base Audit)】 - 【物理的環境】
#    R本体、ライブラリ、ファイルの「器」があるかを確認。
# 【第2層：論理監査 (Logic Audit)】 - 【脳（ロジック）の健全性】
#    ZigZagやエリオット計算式が「正しくロードされ、使える状態か」を確認。
# 【第3層：供給監査 (Supply Audit)】 - 【燃料（データ）の検品】
#    CSVを五段階関門で精査。
# 【第4層：事故記録 (Record Audit)】 - 【ブラックボックス】
#    事故の瞬間の足跡（Traceback）を保存・展示。
# ==============================================================================

source("global.R")

ui <- fluidPage(
  titlePanel("ElliottWave Pro System v8.0"),
  sidebarLayout(
    sidebarPanel(
      selectInput("main_select", "CSVファイル", choices = list.files(pattern="\\.csv$")),
      checkboxInput("debug_mode", "🛠️ 第3層：物理ブラウザ起動", FALSE)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("📈 チャート", plotlyOutput("mtf_plot")),
        # ここで確実に EW_Pro_AuditUI を呼ぶ
        tabPanel("🔍 多重防御監査", EW_Pro_AuditUI("audit_engine"))
      )
    )
  )
)

server <- function(input, output, session) {
  # ... (価格データ取得ロジック等)
  
  # --- 85行目付近：監査エンジンの物理接続 ---
  # ここで確実に EW_Pro_AuditServer を呼ぶ
  EW_Pro_AuditServer("audit_engine", constraints = list(
    path = reactive({ input$main_select }),
    debug = reactive({ input$debug_mode })
  ))
}

shinyApp(ui, server)