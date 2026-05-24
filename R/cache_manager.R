# R/cache_manager.R
# ==========================================================
# 分割実行・永続化マネージャー
# ==========================================================

CACHE_DIR <- "data_cache"
if (!dir.exists(CACHE_DIR)) dir.create(CACHE_DIR, recursive = TRUE)

# --- 汎用保存関数 ---
save_to_cache <- function(data, label, filename) {
  base_name <- tools::file_path_sans_ext(basename(filename))
  target_path <- file.path(CACHE_DIR, paste0(base_name, "_", label, ".rds"))
  saveRDS(data, target_path)
  cat(paste0("📂 [SAVED] ", label, " -> ", target_path, "\n"))
  return(target_path)
}

# --- 汎用読み込み・計算実行関数 (再計算防止の核心) ---
get_or_calculate <- function(label, filename, calc_func) {
  base_name <- tools::file_path_sans_ext(basename(filename))
  target_path <- file.path(CACHE_DIR, paste0(base_name, "_", label, ".rds"))
  
  if (file.exists(target_path)) {
    cat(paste0("🚀 [EXTRACT] キャッシュを利用 (再計算なし): ", target_path, "\n"))
    return(readRDS(target_path))
  } else {
    cat(paste0("⚙️ [CALC] 計算を実行し、保存します...\n"))
    result <- calc_func()
    saveRDS(result, target_path)
    return(result)
  }
}