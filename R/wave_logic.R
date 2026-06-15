# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R
# R/wave_logic.R
calculate_elliott_labels <- function(df, zz_vec) {
  if (is.null(zz_vec)) return(NULL)
  idx <- which(!is.na(zz_vec))
  if (length(idx) < 2) return(NULL)
  
  price <- zz_vec[idx]
  N <- length(idx)
  
  # 波動型分類の基本ロジック
  # (ここに、しげじい様と確認したダイアゴナル/トライアングル判定が入ります)
  
  # 例：ダイアゴナルの簡易判定
  is_diagonal <- FALSE
  if (N >= 5) {
    w1 <- abs(price[2] - price[1])
    w3 <- abs(price[4] - price[3])
    if (w1 > w3) is_diagonal <- TRUE
  }
  
  # 暫定ラベル（修正が必要な場合はここを調整します）
  labels <- if(is_diagonal) paste0("(", 1:N, ")Diag") else paste0("(", 1:N, ")")
  
  return(data.frame(idx = idx, price = price, label = labels))
}
