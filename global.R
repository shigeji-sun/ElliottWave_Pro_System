# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R

# 🛑 【第4層：事故記録】エラー発生時にTracebackを物理保存する保険
options(error = function() {
  log_content <- c(
    "【ElliottWave Pro 物理事故記録】",
    paste("発生時刻:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    "",
    "【エラー内容】", geterrmessage(),
    "",
    "【足跡（Traceback）】", capture.output(traceback(6))
  )
  writeLines(log_content, "ERROR_TRACEBACK.txt")
})

suppressPackageStartupMessages({
  library(shiny); library(plotly); library(dplyr); library(lubridate); library(future); library(TTR)
})

# 🚀 【第1層：基盤監査】Rocketレポート
cat("\n##################################################\n")
cat(sprintf("🚀 【ElliottWave Pro】 物理基盤監査レポート ( %s )\n", format(Sys.time(), "%H:%M:%S")))
cat("##################################################\n\n")

# 物理ツリーの表示（階層の透明化）
draw_tree <- function(path, prefix = "") {
  files <- list.files(path, full.names = FALSE)
  files <- files[!grepl("^(_archives_legacy|agent-core|logs|\\.git|\\.Rproj)", files)]
  for (i in seq_along(files)) {
    char <- if (i == length(files)) "└── " else "├── "
    cat(prefix, char, files[i], "\n", sep = "")
    if (dir.exists(file.path(path, files[i]))) draw_tree(file.path(path, files[i]), paste0(prefix, "    "))
  }
}
cat("【基盤 1/2】 システム階層ツリー...\n")
draw_tree(".")

# ライブラリとツールの実測
cat("\n【基盤 2/2】 品質管理・並列ツール...\n")
pkgs <- c("devtools", "testthat", "future")
for(p in pkgs) {
  status <- if(requireNamespace(p, quietly = TRUE)) paste0("✅ v", packageVersion(p)) else "❌ 未導入"
  cat(sprintf("  💎 %-10s : %s\n", p, status))
}
plan(multisession)

source("R/load_data.R"); source("R/wave_logic.R"); source("R/audit.R")
cat("\n>>> 全基盤の健全性を確認。テイクオフします。\n\n")