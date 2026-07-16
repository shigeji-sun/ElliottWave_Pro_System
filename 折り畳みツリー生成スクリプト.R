# Rの標準機能（htmltools パッケージ）だけを使って、完全にエクスプローラー風のデザインで、クリックするとアコーディオンのようにフォルダが開閉するHTMLファイルを自動生成しましょう。
# 
# 文字化け対策版スクリプト
# list.files() で取得した段階で、パスの文字列を強制的に UTF-8 に変換する処理を追加しています。
library(htmltools)

# 対象ディレクトリ
dir_path <- "C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/"
dir_path <- trimws(dir_path)

# 再帰的にHTMLのリスト構造を構築する関数
build_html_tree <- function(path) {
  items <- list.files(path, full.names = TRUE)
  if (length(items) == 0) return(NULL)
  
  # 【文字化け対策】パス文字列を強制的にUTF-8に変換
  items <- enc2utf8(items)
  
  # フォルダとファイルを分離
  is_dir <- file.info(items)$isdir
  dirs <- items[is_dir]
  files <- items[!is_dir]
  
  html_list <- list()
  
  # 1. フォルダの処理
  for (d in dirs) {
    name <- basename(d)
    content <- build_html_tree(d)
    
    html_list <- c(html_list, list(
      tags$details(
        tags$summary(paste0("📁 ", name)),
        tags$div(style = "margin-left: 20px;", content)
      )
    ))
  }
  
  # 2. ファイルの処理
  for (f in files) {
    name <- basename(f)
    html_list <- c(html_list, list(
      tags$div(style = "margin-left: 20px; padding: 2px 0;", paste0("📄 ", name))
    ))
  }
  
  return(tagList(html_list))
}

# HTMLの全体骨格を作成
root_name <- basename(enc2utf8(dir_path))
tree_html <- build_html_tree(dir_path)

page <- tags$html(
  tags$head(
    tags$meta(charset = "utf-8"), # ブラウザにUTF-8であることを伝える
    tags$title("Folder Tree"),
    tags$style(HTML("
      body { font-family: 'Segoe UI', 'Meiryo', sans-serif; font-size: 14px; background: #fff; color: #333; padding: 20px; }
      summary { cursor: pointer; padding: 4px 0; font-weight: bold; outline: none; list-style: none; user-select: none; }
      summary::-webkit-details-marker { display: none; }
      summary::before { content: '▶ '; color: #888; display: inline-block; width: 15px; font-size: 10px; transition: transform 0.1s; }
      details[open] > summary::before { transform: rotate(90deg); }
      details { margin: 2px 0; }
    "))
  ),
  tags$body(
    tags$h3(style = "border-bottom: 2px solid #ccc; padding-bottom: 5px;", enc2utf8(dir_path)),
    tags$details(open = NA, 
                 tags$summary(paste0("📂 ", root_name)),
                 tags$div(style = "margin-left: 20px;", tree_html)
    )
  )
)

# HTMLファイルとして保存
output_file <- file.path(dir_path, "folder_tree.html")

# 【文字化け対策】接続（Connection）をUTF-8に指定して書き出す
con <- file(output_file, open = "w", encoding = "UTF-8")
writeLines(as.character(page), con, useBytes = TRUE)
close(con)

# 自動でブラウザを開く
utils::browseURL(output_file)
