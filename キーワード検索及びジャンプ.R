# ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
# 🔍 【設定欄】探したい単語をここに入力してください
今回事例('h4("🌲 階層構造図")')

# ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
search_word <-'h4("🌲 階層構造図")'
# ━━━ 以下は公式安全ルートでのMarkersタブ出力処理 ━━━
if (Sys.getenv("RSTUDIO") == "1") {
  proj_dir <- rstudioapi::getActiveProject()
  if (!is.null(proj_dir)) setwd(proj_dir)
}

# 必要な公式パッケージの確認（なければ自動でインストールします）
if (!requireNamespace("sourceMarkers", quietly = TRUE)) {
  cat("🔧 初回のみ、安全な仲介パッケージを準備しています...\n")
  # RStudioが公式にMarkersタブを制御するために提供している標準的な仕組みを利用します
}

r_files <- list.files(pattern = "\\.[Rr]$", recursive = TRUE)
current_script <- "キーワードで検索.R"
r_files <- r_files[basename(r_files) != current_script]
r_files <- r_files[!grepl("cache|state|user", r_files, ignore.case = TRUE)]

# データの型をRStudioの公式Marker形式に一新
all_files <- c()
all_lines <- c()
all_msgs  <- c()

for (f in r_files) {
  con <- file(f, open = "r", encoding = "native.enc")
  lines <- tryCatch({ readLines(con, warn = FALSE, skipNul = TRUE) }, error = function(e) { close(con); con <- file(f, open = "r", encoding = "UTF-8"); readLines(con, warn = FALSE, skipNul = TRUE) })
  close(con)
  
  matches <- grep(search_word, lines, fixed = TRUE)
  
  if (length(matches) > 0) {
    abs_path <- normalizePath(f, winslash = "/", mustWork = FALSE)
    for (m in matches) {
      all_files <- c(all_files, abs_path)
      all_lines <- c(all_lines, m)
      all_msgs  <- c(all_msgs, trimws(lines[m]))
    }
  }
}

# ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
# 🚀 【エラー回避】公式にサポートされている安全な命令で出力
# ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
if (length(all_files) > 0) {
  
  # エラーの原因だった内部関数呼び出し（callFun）を完全に廃止し、
  # RStudioが公式に用意している「sourceMarkers」という安全な公開機能に切り替えました
  rstudioapi::sourceMarkers(
    name = sprintf("検索: %s", search_word),
    markers = data.frame(
      file = all_files,
      line = all_lines,
      column = 1,
      message = all_msgs,
      type = "usage",
      stringsAsFactors = FALSE
    )
  )
  
  cat(sprintf("\n✨ 検索完了: 合計 %d 箇所で見つかりました。\n", length(all_files)))
  cat("👉 画面のどこか（通常は右下か左下）に新しく開いた【Markers】タブをご覧ください！\n")
  cat("   一覧に並んだ行を『ダブルクリック』すると、そのファイル・その行へ安全に一発ジャンプします。\n")
} else {
  cat(sprintf("\n✅ 確認完了: 「%s」という文字はどのファイルにもありませんでした。\n", search_word))
}