# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/globals.R

# R CMD check における「正体不明の変数」ノートを根絶します
utils::globalVariables(c(
  "日付", "時間", "始値", "高値", "安値", "終値", "出来高",
  "datetime_posix", "datetime", "Open", "High", "Low", "Close",
  ".", "BASE_DIR", "DATA_DIR", "LOG_DIR", "CRASH_LOG"
))

# 監査ログ用の状態保持
if(!exists(".AUDIT_RESULTS")) .AUDIT_RESULTS <- list()