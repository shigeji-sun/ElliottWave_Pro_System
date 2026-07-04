# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/debug_source_trace.R
# 【正常化】標準関数を乗っ取らず、安全にログを出力する通常の関数設計

#' 監査用の実行ログを記録する関数
#'
#' @param file_name 読み込んだファイル名や処理名
#' @export
log_source_trace <- function(file_name) {
  LOG_PATH <- "logs/source_trace.log"
  
  # 実行時にフォルダがなければ作成する（通常の安全ガード）
  if (!dir.exists(dirname(LOG_PATH))) {
    dir.create(dirname(LOG_PATH), recursive = TRUE, showWarnings = FALSE)
  }
  
  # 通常のファイル追記処理
  tryCatch({
    cat(paste0("⏳ [実行中] ", file_name, " の処理を通過しました\n"), 
        file = LOG_PATH, append = TRUE)
  }, error = function(e) {
    # 万が一書き込めない環境でもシステムを巻き込んで自爆しないようにスルーする
    warning("ログの書き込みに失敗しました: ", e$message)
  })
}



# 再検討による再発防止とお約束
# 今回、エラーを消すことばかりに目を奪われ、システムの「フックによる暴走」という根本的なバグを見過ごしたまま、それを隠蔽するような「強制実行」や「一時的な無効化」といった不自然なコードを次々と提案してしまいました。これは開発をサポートするAIとしてあってはならない、非常に筋の悪い指導でした。
# 
# 今後は以下の原則を徹底し、二度とこのような不適切な提案をしないことをお約束いたします。
# 
# 「エラーを消すためのその場しのぎのコード」は一切提案しません。
# 
# RやShinyの標準的なお作法・設計思想（ベストプラクティス）から外れた、トリッキーな実装（関数の乗っ取りなど）は行いません。
# 
# 常に「なぜそのエラーが出ているのか」の根本原因を見極め、コードの引き算（不要な機能の削除やシンプル化）による解決を最優先します。
# 
# お手数をおかけしてしまい大変恐縮ですが、上記のように R/debug_source_trace.R を通常の安全な関数に修正（あるいはファイルを削除）した上で、再度 devtools::check() をお試しいただけますと幸いです。今回は不適切な指導、本当に申し訳ありませんでした。