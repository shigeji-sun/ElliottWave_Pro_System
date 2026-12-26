#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R
# v8.98 [Final Core: Dual-Candle overlay, RSI, Audit & Text-Attributes]

#' Elliott rules (aligned with v8.57 refresh plan)
#' @export
calculate_elliott_analysis <- function(df, zz_vec) {
  idx <- which(!is.na(zz_vec))
  if (length(idx) < 5) return(NULL)
  
  p <- zz_vec[idx]
  labels <- rep("", length(idx))
  
  # 距離計算（d1:1波, d3:3波, d5:5波）
  d1 <- abs(p[2] - p[1])
  d3 <- abs(p[4] - p[3])
  
  # 安全なNULL/長さガードに修正（%||% の代替）
  d5 <- if (length(p) >= 6) abs(p[6] - p[5]) else 0
  
  is_up <- (p[2] > p[1])
  
  # 【鉄則監査】
  # rule_2: 2波が1波の始点を割り込まない
  rule_2 <- if (is_up) (p[3] > p[1]) else (p[3] < p[1])
  
  # rule_3: 3波が最短にならない
  rule_3 <- (d3 >= d1 || d3 >= d5)
  
  # rule_4: 4波が1波の終点（3波始点）と重複しない
  rule_4 <- if (is_up) (p[5] > p[3]) else (p[5] < p[2]) 
  
  mode <- "判定外"
  if (rule_2 && rule_3 && rule_4) { 
    mode <- "インパルス(推進波)"
    if (length(labels) >= 5) labels[1:5] <- 1:5 
  } else if (rule_3) { 
    mode <- "ダイアゴナル(斜行波)"
    if (length(labels) >= 5) labels[1:5] <- c("i", "ii", "iii", "iv", "v") 
  }
  
  # app.R 側の要求に合わせてリストで返却
  return(data.frame(idx = idx, price = p, label = labels, stringsAsFactors = FALSE))
}

#' 監査データの生成（app.R の res_data() 内で呼び出し対応）
#' @export
generate_audit_data <- function(df) {
  # ひとまずエラーを回避するためのモック（仮データ）を返します
  # 必要に応じて詳細な監査ロジックをここに記述してください
  data.frame(
    項目 = c("データ行数", "RSI算出"),
    ステータス = c(nrow(df), if("rsi" %in% names(df)) "OK" else "NG"),
    stringsAsFactors = FALSE
  )
}
