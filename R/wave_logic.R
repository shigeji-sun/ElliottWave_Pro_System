# C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/R/wave_logic.R
# v8.98 [Final Core: Dual-Candle overlay, RSI, Audit & Text-Attributes]

# エリオット鉄則 (v8.57 刷新案 準拠)
calculate_wave_audit <- function(df, zz_vec) {
  idx <- which(!is.na(zz_vec)); if (length(idx) < 5) return(NULL)
  p <- zz_vec[idx]; labels <- rep("", length(idx))
  
  # 距離計算（d1:1波, d3:3波, d5:5波）
  d1 <- abs(p[2]-p[1]); d3 <- abs(p[4]-p[3])
  # %||% 演算子によるNULLガード
  d5 <- abs(p[6]-p[5]) %||% 0
  
  is_up <- (p[2] > p[1])
  
  # 【鉄則監査】
  # rule_2: 2波が1波の始点を割り込まない
  rule_2 <- if(is_up) (p[3] > p[1]) else (p[3] < p[1])
  # rule_3: 3波が最短にならない
  rule_3 <- (d3 >= d1 || d3 >= d5)
  # rule_4: 4波が1波の終点（3波始点）と重複しない
  rule_4 <- if(is_up) (p[5] > p[3]) else (p[5] < p[2]) # 重複判定
  
  mode <- "判定外"
  if(rule_2 && rule_3 && rule_4) { 
    mode <- "インパルス(推進波)"
    labels[1:5] <- 1:5 
  } else if(rule_3) { 
    mode <- "ダイアゴナル(斜行波)"
    labels[1:5] <- c("i","ii","iii","iv","v") 
  }
  
  return(list(res=data.frame(idx=idx, price=p, label=labels, stringsAsFactors=F), mode=mode))
}