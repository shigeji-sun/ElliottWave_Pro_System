#C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/inst/shiny/監査レポート_システム構造図.R
# =====================================================================
# 🛠️ 監査ボード: 主要システム階層構造レポート 自動生成ツール（半永久保存版）
# =====================================================================
# 【使い方】このファイルを開いて「Source」ボタンを押すか、全選択して実行してください。
#           いつでも最新の実行環境ファイルを厳選した構造図が自動生成されます。

# 1. 実行しているこのファイルの位置からプロジェクトのルートを自動特定
if (Sys.getenv("RSTUDIO") == "1") {
  proj_dir <- rstudioapi::getActiveProject()
  if (!is.null(proj_dir)) setwd(proj_dir)
}
root_dir <- getwd()

# 2. 厳選ルール定義（実行に必要な主要フォルダ・ファイルのみを許可）
target_dirs  <- c("R", "inst", "shiny", "www", "data")
target_files <- c("app.R", "ui.R", "server.R", "global.R", "DESCRIPTION", "NAMESPACE")

# 3. 保存先レポートファイルの固定パスを定義（いつでもアクセスできる場所）
# アプリのコアとなる inst/shiny フォルダ内にレポートを蓄積します
report_dir <- file.path(root_dir, "inst", "shiny")
if (!dir.exists(report_dir)) dir.create(report_dir, recursive = TRUE)
report_file_path <- file.path(report_dir, "監査レポート_システム構造図.R")

# 4. ディレクトリ内の全ファイル・フォルダの解析
all_paths <- list.files(root_dir, recursive = TRUE, full.names = FALSE, include.dirs = TRUE)

# レポートのヘッダー部分を定義
tree_lines <- c(
  "#' =====================================================================",
  sprintf("#' 📋 監査レポート: システム階層構造図（生成日時: %s）", Sys.time()),
  "#' =====================================================================",
  "#' 【ヒント】各フォルダの左側にある「▶」や「▼」を押すと、階層を折りたたむことができます。",
  "#' =====================================================================",
  "# ---- [▼ ElliottWave_Pro_System ルート直下] ----"
)

# 階層木を組み立てる内部関数
build_tree <- function(current_rel_path, depth) {
  lines <- c()
  files_and_dirs <- list.files(file.path(root_dir, current_rel_path), full.names = FALSE)
  
  # フォルダを先、ファイルを後にソート
  is_dir <- sapply(files_and_dirs, function(x) dir.exists(file.path(root_dir, current_rel_path, x)))
  dirs <- files_and_dirs[is_dir]
  files <- files_and_dirs[!is_dir]
  
  indent <- paste0(rep("  ", depth), collapse = "")
  
  # 📁 フォルダ階層の処理
  for (d in dirs) {
    if (depth == 0 && !(d %in% target_dirs)) next
    if (grepl("cache|state|user|legacy|old|test|監査", d, ignore.case = TRUE)) next
    
    # RStudioの折り込み機能（セクションマーク）に対応した記述法
    lines <- c(lines, sprintf("%s# ---- [📁 %s /] ----", indent, d))
    
    sub_path <- if(current_rel_path == "") d else file.path(current_rel_path, d)
    sub_lines <- build_tree(sub_path, depth + 1)
    if (length(sub_lines) > 0) lines <- c(lines, sub_lines)
  }
  
  # 📄 ファイル階層の処理Q
  for (f in files) {
    if (depth == 0 && !(f %in% target_files)) next
    if (!grepl("\\.(R|rmd|qmd|yaml|yml|csv|rds|txt|html|css|js)$", f, ignore.case = TRUE)) next
    if (grepl("cache|state|user|監査", f, ignore.case = TRUE)) next
    
    lines <- c(lines, sprintf("%s#   📄 %s", indent, f))
  }
  return(lines)
}

# 木構造の組み立てを実行
body_lines <- build_tree("", 0)
tree_lines <- c(tree_lines, body_lines, "# ---- [▲ 構造図の末尾] ----")

# 5. ファイルへ半永久的に保存（UTF-8で固定上書き）
con_out <- file(report_file_path, open = "w", encoding = "UTF-8")
writeLines(tree_lines, con_out, useBytes = TRUE)
close(con_out)

# 6. RStudioの画面上に完成したレポートを自動で開いてジャンプ
if (Sys.getenv("RSTUDIO") == "1") {
  rstudioapi::navigateToFile(report_file_path)
}

cat("\n━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")
cat("✨ 監査レポートの固定出力に成功しました！\n")
cat(sprintf("📂 保存先: %s\n", report_file_path))
cat("💡 今後プロジェクトの内容が変わっても、このスクリプトを実行するだけで\n")
cat("   いつでも最新の『折り込み機能付き構造図』に自動で書き換わります。\n")
cat("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n")