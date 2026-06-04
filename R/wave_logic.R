# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R

# ==============================================================================
# 【第2層：論理監査（Logic Audit）】波動ロジック本体
# ==============================================================================
calculate_elliott_labels <- function(df, zz_vec) {
  # --- 論理チェック関門 ---
  if (is.null(zz_vec)) return(NULL)
  
  idx <- which(!is.na(zz_vec))
  if (length(idx) < 2) return(NULL)
  
  price <- zz_vec[idx]
  
  # 物理的な山・谷の判別ロジック
  types <- sapply(2:(length(idx)-1), function(i) {
    if (price[i] > price[i-1] && price[i] > price[i+1]) return("peak")
    if (price[i] < price[i-1] && price[i] < price[i+1]) return("trough")
    return("mid")
  })
  types <- c(ifelse(price[1] < price[2], "trough", "peak"), types, 
             ifelse(price[length(idx)] > price[length(idx)-1], "peak", "trough"))
  
  pattern <- c("(1)", "(2)", "(3)", "(4)", "(5)", "(A)", "(B)", "(C)")
  labels <- rep(pattern, length.out = length(idx))
  
  return(data.frame(idx = idx, price = price, type = types, label = labels, stringsAsFactors = FALSE))
}