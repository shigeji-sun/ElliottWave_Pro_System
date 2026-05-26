# global.R - ElliottWave Pro System Optimized

# 1. 監査エンジンが要求する高速化キャッシュ管理の実装
if(file.exists("R/cache_manager.R")) {
  source("R/cache_manager.R")
  message("⚡ [ACTIVE] キャッシュ管理エンジンが稼働しました")
}

# 2. メモリと描画の最適化設定
options(shiny.maxRequestSize = 500 * 1024^2)
options(plotly.max_render = 2000)
gc(verbose = FALSE)

# 3. システム稼働状況のログ出力
message("🚀 [READY] システム全体の最適化設定をロード完了")
