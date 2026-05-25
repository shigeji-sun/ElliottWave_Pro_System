# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/EW_Pro_DrawEngine.R
# ElliottWave Pro - 作図・マグネット吸着エンジン (v1.0)

# --- [1] マグネット・スナップ (高精度吸着) ---
snap_to_candle <- function(df, target_x, target_y) {
  req(df, target_x, target_y)
  
  # 日時の変換と最寄り検索
  target_dt <- as.POSIXct(target_x, origin="1970-01-01", tz="UTC")
  idx <- which.min(abs(as.numeric(df$datetime) - as.numeric(target_dt)))
  
  if (length(idx) == 0) return(list(x = target_x, y = target_y))
  
  # その足のOHLCを取得
  candle <- df[idx, ]
  points <- c(candle$High, candle$Low, candle$Open, candle$Close)
  
  # 最も近い価格(y)にスナップ
  snap_y <- points[which.min(abs(points - target_y))]
  
  return(list(x = candle$datetime, y = snap_y))
}

# --- [2] 図形描画ロジック ---
# トレンドライン描画
create_pro_line <- function(p1, p2, color = "rgba(255, 0, 0, 0.8)", width = 2) {
  list(
    type = "line",
    x0 = p1$x, y0 = p1$y, x1 = p2$x, y1 = p2$y,
    line = list(color = color, width = width),
    xref = "x", yref = "y"
  )
}

# --- [3] Undo/Redo 管理 ---
manage_history <- function(stack, new_item, max_size = 30) {
  updated <- c(list(new_item), stack)
  if(length(updated) > max_size) updated <- updated[1:max_size]
  return(updated)
}
