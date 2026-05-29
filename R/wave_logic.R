# R/wave_logic.R (波動計算・MTF線形同期版)
# ElliottWave Pro - 波動計算モジュール (数学的に正しいMTF同期)

get_mtf_zigzag <- function(df_htf, df_main, zz_pct) {
  if (is.null(df_htf) || nrow(df_htf) < 2) return(NULL)
  
  # 1. 上位足(HTF)でZigZagを計算
  zz_htf <- TTR::ZigZag(df_htf[,c("High","Low")], change = zz_pct, percent = TRUE)
  
  # 2. 有効なデータ点（NA以外）を特定
  valid_idx <- !is.na(zz_htf)
  if(sum(valid_idx) < 2) return(NULL)
  
  # 3. 【数学的同期】上位足のZigZagライン（直線）をメイン足の時間軸に補間
  # これにより、頂点が画面外にあっても、画面内を通る「正しい傾斜」のラインが描画されます
  zz_interp <- approx(
    x = as.numeric(df_htf$datetime_posix[valid_idx]), 
    y = zz_htf[valid_idx], 
    xout = as.numeric(df_main$datetime_posix),
    rule = 2
  )$y
  
  # 4. 描画用データ作成
  df_plot <- data.frame(
    x_label = df_main$x_label,
    price = zz_interp
  )
  
  return(df_plot)
}
