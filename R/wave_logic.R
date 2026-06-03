# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R

calculate_elliott_labels <- function(df, zz) {
  # 1. ZigZagの有効な頂点インデックスを取得
  valid_idx <- which(!is.na(zz))
  if (length(valid_idx) < 3) return(NULL)
  
  # 2. 物理的な「角（頂点）」のみを抽出
  # 直線の途中の点は排除し、方向が変わる点だけを残す
  vertices <- c()
  for (i in 2:(length(valid_idx) - 1)) {
    curr <- valid_idx[i]
    prev <- valid_idx[i-1]
    next_ <- valid_idx[i+1]
    
    # 傾きが変わる（＝極値）を判定
    if ((zz[curr] > zz[prev] && zz[curr] > zz[next_]) || 
        (zz[curr] < zz[prev] && zz[curr] < zz[next_])) {
      vertices <- c(vertices, curr)
    }
  }
  
  # 始点と終点も頂点として扱う（MT4準拠）
  vertices <- c(valid_idx[1], vertices, valid_idx[length(valid_idx)])
  vertices <- unique(sort(vertices))
  
  if (length(vertices) < 2) return(NULL)
  
  # 3. 山・谷の属性付与とエリオットカウント
  labels <- data.frame(
    idx = vertices,
    price = zz[vertices],
    label = paste0("(", (0:(length(vertices)-1) %% 5) + 1, ")"),
    stringsAsFactors = FALSE
  )
  
  # 前後の値を見て「山(peak)」か「谷(valley)」かを物理判定
  labels$type <- "peak" # デフォルト
  for(i in 1:nrow(labels)) {
    curr_p <- labels$price[i]
    if (i == 1) {
      labels$type[i] <- if(curr_p < labels$price[i+1]) "valley" else "peak"
    } else if (i == nrow(labels)) {
      labels$type[i] <- if(curr_p < labels$price[i-1]) "valley" else "peak"
    } else {
      # 両隣より高ければ山、低ければ谷
      labels$type[i] <- if(curr_p > labels$price[i-1]) "peak" else "valley"
    }
  }
  
  return(labels)
}