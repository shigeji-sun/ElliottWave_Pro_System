library(htmltools)

# 対象ディレクトリ
dir_path <- "C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/"
dir_path <- trimws(dir_path)

# 再帰的にHTMLのリスト構造を構築する関数
build_html_tree <- function(path) {
  # Windows標準の文字コード（CP932）のままファイル一覧を取得
  items <- list.files(path, full.names = TRUE)
  if (length(items) == 0) return(NULL)
  
  # フォルダとファイルを分離（生パスのまま判定）
  is_dir <- file.info(items)$isdir
  dirs <- items[is_dir]
  files <- items[!is_dir]
  
  html_list <- list()
  
  # 1. フォルダの処理
  for (d in dirs) {
    # 表示する名前だけを、CP932からUTF-8へ正しく変換
    name_utf8 <- iconv(basename(d), from = "CP932", to = "UTF-8")
    
    content <- build_html_tree(d) # 次の階層へ（生のパスを渡す）
    
    html_list <- c(html_list, list(
      tags$details(
        tags$summary(paste0("📁 ", name_utf8)),
        tags$div(style = "margin-left: 20px;", content)
      )
    ))
  }
  
  # 2. ファイルの処理
  for (f in files) {
    # 表示する名前だけを、CP932からUTF-8へ正しく変換
    name_utf8 <- iconv(basename(f), from = "CP932", to = "UTF-8")
    
    html_list <- c(html_list, list(
      tags$div(style = "margin-left: 20px; padding: 2px 0;", paste0("📄 ", name_utf8))
    ))
  }
  
  return(tagList(html_list))
}

# ルートフォルダ名の文字コード変換
root_name <- iconv(basename(dir_path), from = "CP932", to = "UTF-8")
# パス全体の表示用文字コード変換
dir_path_utf8 <- iconv(dir_path, from = "CP932", to = "UTF-8")

# ツリーの構築
tree_html <- build_html_tree(dir_path)

# HTMLページの作成
page <- tags$html(
  tags$head(
    tags$meta(charset = "utf-8"),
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
    tags$h3(style = "border-bottom: 2px solid #ccc; padding-bottom: 5px;", dir_path_utf8),
    tags$details(open = NA, 
                 tags$summary(paste0("📂 ", root_name)),
                 tags$div(style = "margin-left: 20px;", tree_html)
    )
  )
)

# HTMLファイルとして出力（UTF-8で保存）
output_file <- file.path(dir_path, "folder_tree.html")
con <- file(output_file, open = "w", encoding = "UTF-8")
writeLines(as.character(page), con, useBytes = TRUE)
close(con)

# ブラウザで開く
utils::browseURL(output_file)