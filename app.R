#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R

# --- 究極のエラー回避プロトコル ---
# trace_log 不在によるクラッシュを物理的に阻止します
assign("trace_log", tempfile(), envir = .GlobalEnv)
try(base::untrace(base::source), silent = TRUE)

library(shiny)
library(plotly)
library(shinyjs)
library(shinydashboard)
library(DT)
library(dplyr)
library(lubridate)

# 診断ツール（エラーの源）を通さず、本体ファイルのみを安全に結合
message(">>> Loading core system files (UI/SERVER/GLOBAL)...")

# global.R に必要な定義をすべて読み込む
source("global.R", local = FALSE)
source("ui.R", local = FALSE)
source("server.R", local = FALSE)

# 起動
message(">>> Starting ElliottWave Pro System (Clean Start)...")
shinyApp(ui = ui, server = server)
