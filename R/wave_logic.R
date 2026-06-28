# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R
# v8.84 [Strict Branching: 1-5 / ABC / A-E with Bar Counts]

calculate_elliott_analysis <- function(df, zz_vec) {
  idx <- which(!is.na(zz_vec))
  if (length(idx) < 2) return(NULL)
  
  price <- zz_vec[idx]
  N <- length(idx)
  bar_counts <- c(0, diff(idx)) # 頂点間の本数カウント
  labels <- rep("", N)
  w <- abs(diff(price))
  
  if (N >= 5) {
    p1 <- price[1:5]; d1 <- abs(p1[2]-p1[1]); d3 <- abs(p1[4]-p1[3]); d5 <- abs(p1[5]-p1[4])
    
    # 収束三角形 (w1 > w2 > w3 > w4)
    is_tri <- (w[1] > w[2]) && (w[2] > w[3]) && (w[3] > w[4])
    
    # 重複(Overlap)判定
    is_up <- (p1[3] > p1[1])
    overlap <- if(is_up) (p1[4] < p1[2]) else (p1[4] > p1[2])
    
    # 指示済み鉄則: 3波最短禁止 ＆ 重複なし
    is_imp <- (!overlap) && (d3 >= d1 || d3 >= d5)
    
    if (is_tri) {
      labels[1:5] <- c("(A)", "(B)", "(C)", "(D)", "(E)")
    } else if (is_imp) {
      labels[1:5] <- c("(1)", "(2)", "(3)", "(4)", "(5)")
    } else if (overlap) {
      labels[1:5] <- c("i", "ii", "iii", "iv", "v") # ダイアゴナル
    } else {
      labels[1:3] <- c("(A)", "(B)", "(C)")
    }
  } else if (N >= 3) {
    labels[1:3] <- c("(A)", "(B)", "(C)")
  }
  
  # 波動カウントラベル ＋ [本数] の統合表記
  res_label <- paste0(labels, "\n[", bar_counts, "]")
  
  return(data.frame(idx = idx, price = price, label = res_label, stringsAsFactors = FALSE))
}