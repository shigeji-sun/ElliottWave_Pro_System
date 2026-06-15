# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R
# global.R (ElliottWave Pro System Optimized)
options(shiny.maxRequestSize = 500 * 1024^2)
options(plotly.max_render = 2000)

# 高速化設定: 有効
gc(verbose = FALSE)

# 必要なスクリプトの読込（必要に応じて追加してください）
# source("R/load_data.R")

message("🚀 [READY] 高速化・メモリ最適化設定を適用しました")