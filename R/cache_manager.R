# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/cache_manager.R
# ==========================================================
# ElliottWave Pro: 高速キャッシュ管理部門 (Cache Manager)
# ==========================================================

CACHE_DIR <- file.path(getwd(), "data_cache")
if (!dir.exists(CACHE_DIR)) dir.create(CACHE_DIR, recursive = TRUE)

# データとパラメータから一意の鍵を生成
generate_cache_key <- function(df, params) {
  if (is.null(df) || nrow(df) == 0) return("empty")
  # 行数、開始/終了時間、パラメータを組み合わせてハッシュ化
  content_info <- paste(
    nrow(df), 
    as.numeric(df$DateTime[1]), 
    as.numeric(df$DateTime[nrow(df)]), 
    paste(params, collapse = "_"),
    sep = "_"
  )
  return(digest::digest(content_info, algo = "md5"))
}

# キャッシュの取得
get_cached_result <- function(key, prefix = "zigzag") {
  file_path <- file.path(CACHE_DIR, paste0(prefix, "_", key, ".rds"))
  if (file.exists(file_path)) {
    return(readRDS(file_path))
  }
  return(NULL)
}

# キャッシュの保存
save_to_cache <- function(data, key, prefix = "zigzag") {
  file_path <- file.path(CACHE_DIR, paste0(prefix, "_", key, ".rds"))
  saveRDS(data, file_path)
  # 古いキャッシュの整理（将来実装：ディスク容量節約のため）
}
