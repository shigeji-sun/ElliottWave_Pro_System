# 必要なパッケージのインストール（初回のみ）
#install.packages(c("data.tree", "collapsibleTree"))

library(collapsibleTree)

# 対象ディレクトリ
dir_path <- "C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/"
dir_path <- trimws(dir_path) # 空白対策

# 1. ファイルとフォルダの一覧をすべて取得
all_files <- list.files(dir_path, recursive = TRUE, full.names = FALSE)

# 2. パスを階層ごと（フォルダごと）に分解してデータフレームにする
# 例: "modules/plot_module.R" -> ["modules", "plot_module.R"]
path_list <- strsplit(all_files, "/")
max_depth <- max(sapply(path_list, length))

# 空のデータフレームを用意
df_paths <- data.frame(matrix(NA, nrow = length(all_files), ncol = max_depth))
colnames(df_paths) <- paste0("Level", 1:max_depth)

# 分解したパスをデータフレームに格納
for (i in seq_along(path_list)) {
  df_paths[i, 1:length(path_list[[i]])] <- path_list[[i]]
}

# 最上位にルートフォルダ名を追加
root_name <- basename(dir_path)
df_paths <- cbind(Root = root_name, df_paths)

# 階層の列名リストを作成
hierarchy_cols <- colnames(df_paths)

# 3. 折り畳みツリーを描画
# 3. 折り畳みツリーを描画（printで囲む）
print(
  collapsibleTree(
    df_paths, 
    hierarchy = hierarchy_cols, 
    root = root_name,
    width = 800, 
    height = 600
  )
)