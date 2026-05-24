# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R
library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(dplyr)
library(htmlwidgets)

# --- 🛡️ パス設定 (getwd()ベースで固定) ---
PROJECT_ROOT <- getwd()
DATA_DIR     <- file.path(PROJECT_ROOT, "data_cache")
DRAW_DIR     <- file.path(PROJECT_ROOT, "drawings")
# 過去の成功事例に基づき、CSVの供給源を明示的に定義
CSV_SOURCE   <- file.path(PROJECT_ROOT, "tests", "test-data")


# ディレクトリの自動作成
if (!dir.exists(DATA_DIR)) dir.create(DATA_DIR, recursive = TRUE)
if (!dir.exists(DRAW_DIR)) dir.create(DRAW_DIR, recursive = TRUE)

# --- 波動計算エンジンの読み込み ---
WAVE_ENGINE_PATH <- file.path(PROJECT_ROOT, "R", "wave_detect.R")
if (file.exists(WAVE_ENGINE_PATH)) {
  source(WAVE_ENGINE_PATH)
} else {
  message("⚠️ [Warning] wave_detect.R not found at: ", WAVE_ENGINE_PATH)
}

# --- 細分化モジュールの読み込み (サクサク稼働のためのキャッシュ管理・ロジック分離) ---
source("R/cache_manager.R")
source("R/wave_logic.R")

# --- ユーティリティ関数 ---

# 描画データの保存
save_drawings <- function(shapes, annots) {
  tryCatch({
    saveRDS(list(shapes = shapes, annots = annots), file.path(DRAW_DIR, "state.rds"))
  }, error = function(e) message("❌ [Error] save_drawings failed: ", e$message))
}

# 描画データの読み込み
load_drawings <- function() {
  path <- file.path(DRAW_DIR, "state.rds")
  if (file.exists(path)) {
    tryCatch({
      return(readRDS(path))
    }, error = function(e) {
      message("⚠️ [Warning] state.rds corrupted, returning empty list.")
      return(list(shapes = list(), annots = list()))
    })
  }
  return(list(shapes = list(), annots = list()))
}

# 安全な値の取得
safe_val <- function(x, default) {
  if (is.null(x) || length(x) == 0 || is.na(x[1]) || x[1] == "") default else unname(x[1])
}
