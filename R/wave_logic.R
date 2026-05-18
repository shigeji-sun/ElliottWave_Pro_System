# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R
# ==========================================================
# ElliottWave Pro: 波動解析・ロジック細分化部門 (Wave Logic)
# ==========================================================

# ZigZag解析を実行し、Plotly用の形状リストを返す
calculate_zigzag_shapes <- function(df, threshold = 0.01) {
  # 倉庫番（キャッシュ）に問い合わせ
  params <- list(threshold = threshold, type = "zigzag")
  key <- generate_cache_key(df, params)
  
  cached_zz <- get_cached_result(key)
  if (!is.null(cached_zz)) {
    # message(">>> [CACHE HIT] 倉庫から解析結果を抽出しました")
    return(create_plotly_lines(cached_zz))
  }
  
  # 倉庫になければ計算実行
  zz <- detect_zigzag(df, threshold = threshold)
  
  if (!is.null(zz) && nrow(zz) >= 2) {
    save_to_cache(zz, key) # 次回のために倉庫へ保存
    return(create_plotly_lines(zz))
  }
  return(list())
}

# 解析結果を Plotly の線データ形式に変換
create_plotly_lines <- function(zz) {
  if (is.null(zz) || nrow(zz) < 2) return(list())
  
  lapply(1:(nrow(zz)-1), function(i) {
    list(
      type = "line", 
      x0 = zz$DateTime[i], y0 = zz$Price[i],
      x1 = zz$DateTime[i+1], y1 = zz$Price[i+1],
      line = list(color = "rgba(255, 0, 0, 0.4)", width = 2, dash = "dot"),
      editable = FALSE, 
      is_zigzag = TRUE
    )
  })
}
ion(i) {
    list(
      type = "line", 
      x0 = zz$DateTime[i], y0 = zz$Price[i],
      x1 = zz$DateTime[i+1], y1 = zz$Price[i+1],
      line = list(color = "rgba(255, 0, 0, 0.4)", width = 2, dash = "dot"),
      editable = FALSE, 
      is_zigzag = TRUE
    )
  })
}
