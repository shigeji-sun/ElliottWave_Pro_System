# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R
# v8.93 [Analytical Audit: No Suppressors, Pure Logic]

calculate_elliott_analysis <- function(df, zz_vec) {
  # 頂点インデックスの物理抽出
  idx <- which(!is.na(zz_vec))
  if (length(idx) < 2) return(NULL)
  
  price <- zz_vec[idx]
  labels <- rep("", length(idx))
  bar_counts <- c(0, diff(idx))
  w <- abs(diff(price))
  
  # 指示済みの波動論理分岐（物理判定）
  if (length(idx) >= 9) {
    labels[1:9] <- as.character(1:9)
  } else if (length(idx) >= 5) {
    p1 <- price[1:5]; d1 <- abs(p1[2]-p1[1]); d3 <- abs(p1[4]-p1[3]); d5 <- abs(p1[5]-p1[4])
    is_tri <- (w[1] > w[2]) && (w[2] > w[3]) && (w[3] > w[4])
    is_up <- (p1[3] > p1[1])
    overlap <- if(is_up) (p1[4] < p1[2]) else (p1[4] > p1[2])
    
    if (is_tri) {
      labels[1:5] <- c("(A)","(B)","(C)","(D)","(E)")
    } else if (!overlap && (d3 >= d1 || d3 >= d5)) {
      labels[1:5] <- as.character(1:5)
    } else if (overlap) {
      labels[1:5] <- c("i","ii","iii","iv","v")
    } else {
      labels[1:3] <- c("(A)","(B)","(C)")
    }
  } else if (length(idx) >= 3) {
    labels[1:3] <- c("(A)","(B)","(C)")
  }
  
  return(data.frame(
    idx = idx, 
    price = price, 
    label = paste0(labels, "\n[", bar_counts, "]"), 
    stringsAsFactors = FALSE
  ))
}

generate_audit_data <- function(df) {
  # 監査ボード用データの物理生成
  list(
    report = data.frame(項 = c("行数", "補完"), 値 = c(nrow(df), sum(df$is_filled))),
    logs = df[df$is_filled, "datetime_posix", drop = FALSE][1:min(nrow(df), 10), , drop = FALSE],
    hierarchy = "Root/app.R\nRoot/R/load_data.R\nRoot/R/wave_logic.R"
  )
}