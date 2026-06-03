# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R
options(error = function() {
  # エラーの足跡（Traceback）を取得
  calls <- sys.calls()
  # テキストファイルとして保存
  writeLines(as.character(calls), "ERROR_TRACEBACK.txt")
  cat("\n🛑 エラーの証跡を ERROR_TRACEBACK.txt に物理保存しました。\n")
})

suppressPackageStartupMessages({
  library(shiny)
  library(plotly)
  library(dplyr)
  library(lubridate)
  library(future)
  library(TTR)
  library(DT)
  library(shinycssloaders)
})

# 🚀 【ElliottWave Pro】 物理監査レポート＆階層ツリー復旧
cat("\n")
cat("      .      \n")
cat("     / \\     \n")
cat("    /   \\    \n")
cat("   /     \\   \n")
cat("  | [PRO] |  \n")
cat("  |  [V8] |  \n")
cat("  |_______|  \n")
cat("   |     |   \n")
cat("   |     |   \n")
cat("  /#######\\  \n")
cat(" ########### \n")
cat("##################################################\n")
cat(sprintf("🚀 【ElliottWave Pro】 物理監査レポート ( %s )\n", format(Sys.time(), "%H:%M:%S")))
cat("##################################################\n\n")

cat("【手順 1/6】 💻 物理環境確認...\n")
cat(sprintf("  📁 基準ディレクトリ: %s\n", getwd()))
cat(sprintf("  💎 R 実装版        : %s\n", R.version.string))

cat("\n【手順 2/6】 🌲 システム階層構造（物理ツリー）...\n")
draw_tree <- function(path, prefix = "") {
  files <- list.files(path, full.names = FALSE)
  # 不要なフォルダを除外して透明性を高める
  files <- files[!grepl("^(_archives_legacy|agent-core|logs|\\.git|\\.Rproj)", files)]
  for (i in seq_along(files)) {
    is_last <- (i == length(files))
    char <- if (is_last) "└── " else "├── "
    cat(prefix, char, files[i], "\n", sep = "")
    full_path <- file.path(path, files[i])
    if (dir.exists(full_path)) {
      new_prefix <- if (is_last) paste0(prefix, "    ") else paste0(prefix, "│   ")
      draw_tree(full_path, new_prefix)
    }
  }
}
draw_tree(".")

cat("\n【手順 3/6】 🛠️  ライブラリ実働状況...\n")
pkgs <- c("shiny", "plotly", "future", "TTR", "dplyr", "lubridate")
for(p in pkgs) {
  cat(sprintf("  💎 %-10s : v%-10s ✅ 正常（物理ロード済）\n", p, packageVersion(p)))
}

cat("\n【手順 4/6】 🔍 品質管理・監査ツール...\n")
q_tools <- c("devtools", "testthat", "lintr")
for(t in q_tools) {
  if(requireNamespace(t, quietly = TRUE)) {
    cat(sprintf("  ✅ %-10s : 実働可能 (v%-10s)\n", t, packageVersion(t)))
  } else {
    cat(sprintf("  ❌ %-10s : 未検出（※開発工程の証跡管理に推奨）\n", t))
  }
}

cat("\n【手順 5/6】 ❤️  並列計算エンジン...\n")
plan(multisession)
cat(sprintf("  ⚡ CPU論理コア数: %d\n", parallel::detectCores()))
cat("  🚀 並列リソースの確保に成功\n")

cat("\n【手順 6/6】 🌲 モジュール物理ロード...\n")
source("R/load_data.R")
source("R/wave_logic.R")
source("R/audit.R")
cat("  ✅ 全プログラムの結合完了\n\n")
cat(">>> [SYSTEM ACTIVE] 正常にテイクオフします。\n\n")