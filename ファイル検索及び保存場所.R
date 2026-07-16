# 検索対象フォルダ
search_path <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"

# ui.R を検索
ui_files <- list.files(
  path = search_path,
  pattern = "^ui\\.R$",
  recursive = TRUE,
  full.names = TRUE
)

# 件数表示
cat("見つかった ui.R の数:", length(ui_files), "\n\n")

# 一覧表示
print(ui_files)


########実行結果##########
# 検索対象フォルダ
# > search_path <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
# > 
#   > # ui.R を検索
#   > ui_files <- list.files(
#     +   path = search_path,
#     +   pattern = "^ui\\.R$",
#     +   recursive = TRUE,
#     +   full.names = TRUE
#     + )
# > 
#   > # 件数表示
#   > cat("見つかった ui.R の数:", length(ui_files), "\n\n")
# 見つかった ui.R の数: 1 
# 
# > 
#   > # 一覧表示
#   > print(ui_files)
# [1] "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/inst/shiny/ui.R"