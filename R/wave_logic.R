# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R
# 上位足の頂点をメイン足に数学的にプロットする
get_mtf_zigzag <- function(df_htf, df_main, zz_pct) {
  if (is.null(df_htf) || nrow(df_htf) < 2) return(NULL)
  
  zz_htf <- TTR::ZigZag(df_htf[,c("High","Low")], change = zz_pct, percent = TRUE)
  valid_idx <- !is.na(zz_htf)
  if(sum(valid_idx) < 2) return(NULL)
  
  # 線形補間(approx)による1px精度の同期
  zz_interp <- approx(
    x = as.numeric(df_htf$datetime_posix[valid_idx]), 
    y = zz_htf[valid_idx], 
    xout = as.numeric(df_main$datetime_posix),
    rule = 2
  )$y
  
  return(data.frame(x_label = df_main$x_label, price = zz_interp))
}