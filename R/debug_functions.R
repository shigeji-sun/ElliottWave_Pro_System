# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_functions.R

#' 内部監査レポートを書き出す関数
#' @param msg 記録するメッセージ
#' @export
write_report <- function(msg) {
  # 【標準設計】関数の中で変数（パス）を自己完結させます
  log_f <- "logs/source_trace.log"
  
  # フォルダが存在しない場合は安全のために自動作成（汎用ガード）
  if (!dir.exists(dirname(log_f))) {
    dir.create(dirname(log_f), recursive = TRUE, showWarnings = FALSE)
  }
  
  # ログファイルへの追記実行
  tryCatch({
    base::cat(paste0(msg, "\n"), file = log_f, append = TRUE)
  }, error = function(e) {
    warning("レポートの書き込みに失敗しました: ", e$message)
  })
}