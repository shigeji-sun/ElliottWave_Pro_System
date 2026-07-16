# ===============================================
#  ホルダー内ファイル一覧表示スクリプト検索
# ===============================================

# プロジェクトのルート（ローソク足データー保存ホルダー名：test-data）
proj_root <- "C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/tests/test-data/"

# 再帰的にフォルダごとのファイル一覧を表示
list_files_recursive <- function(path, indent = "") {
  items <- list.files(path, full.names = TRUE)
  for (item in items) {
    if (dir.exists(item)) {
      cat(indent, "[DIR] ", basename(item), "\n", sep = "")
      list_files_recursive(item, paste0(indent, "  "))  # 再帰呼び出し
    } else {
      cat(indent, "- ", basename(item), "\n", sep = "")
    }
  }
}

# 実行
cat("===  プロジェクトのファイル一覧 ===\n")
list_files_recursive(proj_root)




#実行結果
# > # ===============================
# > #  ホルダー内ファイル一覧表示スクリプト検索
#   > # ===============================
# > 
#   > # プロジェクトのルート（ローソク足データー保存ホルダー名：test-data）
#   > proj_root <- "C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/tests/test-data/"
# > 
#   > # 再帰的にフォルダごとのファイル一覧を表示
#   > list_files_recursive <- function(path, indent = "") {
#     +   items <- list.files(path, full.names = TRUE)
#     +   for (item in items) {
#       +     if (dir.exists(item)) {
#         +       cat(indent, "[DIR] ", basename(item), "\n", sep = "")
#         +       list_files_recursive(item, paste0(indent, "  "))  # 再帰呼び出し
#         +     } else {
#           +       cat(indent, "- ", basename(item), "\n", sep = "")
#           +     }
#       +   }
#     + }
# > 
#   > # 実行
#   > cat("===  プロジェクトのファイル一覧 ===\n")
# ===  プロジェクトのファイル一覧 ===
#   > list_files_recursive(proj_root)
# - 10min.csv.rds
# - 10min.csv_v9_utc_final.rds
# - 1min.csv.rds
# - 1min.csv_v4_perfect_sync.rds
# - 1min.csv_v5_sorted_utc.rds
# - 1min.csv_v6_utc_final.rds
# - 1min.csv_v9_utc_final.rds
# - 20min.csv.rds
# - 30min.csv.rds
# - 3min.csv.rds
# - 5min.csv.rds
# - 5min.csv_v9_utc_final.rds
# - 60min.csv.rds
# - 60min.csv_v4_perfect_sync.rds
