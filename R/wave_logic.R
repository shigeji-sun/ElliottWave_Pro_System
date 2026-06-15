# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R

# ==============================================================================
# 【第2層：論理監査（Logic Audit）】高度波動パターン分類・ラベリングエンジン
# ==============================================================================
calculate_elliott_labels <- function(df, zz_vec) {
  # --- 論理チェック関門 ---
  if (is.null(zz_vec)) return(NULL)
  
  idx <- which(!is.na(zz_vec))
  if (length(idx) < 2) return(NULL)
  
  price <- zz_vec[idx]
  N <- length(idx)
  
  # 物理的な山・谷の判別
  types <- sapply(2:(length(idx)-1), function(i) {
    if (price[i] > price[i-1] && price[i] > price[i+1]) return("peak")
    if (price[i] < price[i-1] && price[i] < price[i+1]) return("trough")
    return("mid")
  })
  types <- c(ifelse(price[1] < price[2], "trough", "peak"), types, 
             ifelse(price[length(idx)] > price[length(idx)-1], "peak", "trough"))
  
  # 端点補正（すべての頂点を必ずpeakかtroughに分類）
  for (i in 1:length(types)) {
    if (types[i] == "mid") {
      if (i > 1) {
        types[i] <- ifelse(price[i] > price[i-1], "peak", "trough")
      } else {
        types[i] <- "trough"
      }
    }
  }
  
  labels <- rep("", N)
  pattern_info <- "不明な波動"
  
  if (N == 5) {
    w1 <- abs(price[2] - price[1])
    w2 <- abs(price[3] - price[2])
    w3 <- abs(price[4] - price[3])
    w4 <- abs(price[5] - price[4])
    
    # 1. 収束型トライアングル（Triangle: A-B-C-D-E）の判定
    # すべての内部構成波がジグザグの3波動（3-3-3-3-3構造）であり、値幅が連続して縮小している
    is_triangle <- (w1 > w2) && (w2 > w3) && (w3 > w4)
    
    # 2. ダイアゴナル（Diagonal Wedge: 1-2-3-4-5）の判定
    # すべての内部構成波がジグザグの3波動（3-3-3-3-3構造）であり、かつ第4波が第1波の価格帯に侵入（オーバーラップ）している
    is_uptrend <- (price[3] > price[1]) && (price[5] > price[3])
    is_downtrend <- (price[3] < price[1]) && (price[5] < price[3])
    
    overlap <- FALSE
    if (is_uptrend) {
      overlap <- (price[4] < price[2]) # 第4波安値が第1波高値（P2）を下回る
    } else if (is_downtrend) {
      overlap <- (price[4] > price[2]) # 第4波高値が第1波安値（P2）を上回る
    }
    
    is_diagonal <- (is_uptrend || is_downtrend) && overlap && (w1 > w3)
    
    # 3. 複合修正波（Combination: W-X-Y）の判定
    is_complex <- (!is_triangle) && (!is_diagonal) && (w2 > w1 || w3 > w2)
    
    if (is_triangle) {
      labels <- c("(A)", "(B)", "(C)", "(D)", "(E)")
      pattern_info <- "収束三角形 (Triangle: 3-3-3-3-3)"
    } else if (is_diagonal) {
      labels <- c("(1)Diag", "(2)Diag", "(3)Diag", "(4)Diag", "(5)Diag")
      pattern_info <- "斜め三角形 (Diagonal Wedge: 3-3-3-3-3)"
    } else if (is_complex) {
      labels <- c("(W)", "(X)", "(Y)", "(XX)", "(Z)")[1:5]
      pattern_info <- "複合修正波 (Complex Correction: W-X-Y)"
    } else {
      # 重複のない標準的な推進波（インパルス）
      labels <- c("(1)", "(2)", "(3)", "(4)", "(5)")
      pattern_info <- "標準推進波 (Impulse: 5-3-5-3-5)"
    }
    
  } else if (N == 3) {
    labels <- c("(A)", "(B)", "(C)")
    pattern_info <- "標準修正波 (Zigzag/Flat: A-B-C)"
    
  } else if (N >= 8) {
    # 8点構成（推進5波 ➡️ 修正3波）のスキャン
    w1 <- abs(price[2] - price[1])
    w2 <- abs(price[3] - price[2])
    w3 <- abs(price[4] - price[3])
    w4 <- abs(price[5] - price[4])
    
    is_uptrend <- (price[3] > price[1]) && (price[5] > price[3])
    is_downtrend <- (price[3] < price[1]) && (price[5] < price[3])
    
    overlap <- FALSE
    if (is_uptrend) {
      overlap <- (price[4] < price[2])
    } else if (is_downtrend) {
      overlap <- (price[4] > price[2])
    }
    
    is_diagonal <- (is_uptrend || is_downtrend) && overlap && (w1 > w3)
    
    if (is_diagonal) {
      p1_labels <- c("(1)Diag", "(2)Diag", "(3)Diag", "(4)Diag", "(5)Diag")
    } else {
      p1_labels <- c("(1)", "(2)", "(3)", "(4)", "(5)")
    }
    
    rem_N <- N - 5
    if (rem_N == 5) {
      p2_labels <- c("(A)", "(B)", "(C)", "(D)", "(E)")
      pattern_info <- "推進5波 + 収束三角形(3-3-3-3-3)"
    } else if (rem_N == 3) {
      p2_labels <- c("(A)", "(B)", "(C)")
      pattern_info <- "標準フルサイクル (Impulse 5波 + ABC修正 3波)"
    } else {
      p2_labels <- rep(c("(W)", "(X)", "(Y)", "(XX)", "(Z)"), length.out = rem_N)
      pattern_info <- "推進5波 + 複合修正波(W-X-Y)"
    }
    
    labels <- c(p1_labels, p2_labels)[1:N]
    
  } else {
    pattern <- c("(1)", "(2)", "(3)", "(4)", "(5)", "(A)", "(B)", "(C)")
    labels <- rep(pattern, length.out = N)
    pattern_info <- "変則マルチ波動ガイド"
  }
  
  cat(sprintf("🚀 [WAVE ENGINE DETECTED] %s (頂点数: %d)\n", pattern_info, N))
  
  return(data.frame(idx = idx, price = price, type = types, label = labels, stringsAsFactors = FALSE))
}