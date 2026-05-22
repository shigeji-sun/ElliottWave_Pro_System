# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/ui_diagnose.R
# ==============================================================================
# UI-Server 連動監査エンジン (実績のある regexec 方式)
# ==============================================================================

ui_file <- "EW_Pro_UI.R"
server_file <- "EW_Pro_Server.R"

if (!file.exists(ui_file) || !file.exists(server_file)) {
  cat(" ❌ 診断エラー: UIまたはServerファイルが見つかりません。\n")
} else {
  ui_code <- paste(readLines(ui_file, warn = FALSE), collapse = "\n")
  server_code <- paste(readLines(server_file, warn = FALSE), collapse = "\n")

  # 安定したID抽出器
  extract_ids <- function(code, pattern) {
    # perl=TRUE で高度な正規表現に対応し、gsub でキャプチャグループのみを抽出
    matches <- gregexpr(pattern, code, perl = TRUE)
    if (matches[[1]][1] == -1) return(character(0))
    found <- regmatches(code, matches)[[1]]
    
    # 最初のキャプチャグループ以外を削除する実績のある手法
    ids <- gsub(pattern, "\\1", found)
    unique(na.omit(as.character(ids)))
  }

  cat("\n--- 🧩 UI-Server 連動精密診断 ---")

  # 1. ボタン連動
  ui_btns <- extract_ids(ui_code, "actionButton\\s*\\(\\s*['\"]([^'\"]+)['\"]")
  server_obs <- extract_ids(server_code, "observeEvent\\s*\\(\\s*input\\$([^\\s,()$]+)")

  cat("\n[1] ボタン連動 (ActionButtons):\n")
  for (btn in ui_btns) {
    status <- if (btn %in% server_obs) "✅ Link OK" else "❌ Orphan (不一致)"
    cat(sprintf("   - %-20s: %s\n", btn, status))
    
    if (!(btn %in% server_obs)) {
      cat(paste0("      >> 【不具合箇所】: ボタン '", btn, "' がサーバーで無効です。\n"))
      cat(paste0("      >> 【不一致理由】: UIで定義したIDに対して、Server側に受け皿(observeEvent)がありません。\n"))
      cat(paste0("      >> 【解決策】    : Server側に observeEvent(input$", btn, ", { ... }) を追記します。\n"))
      cat(paste0("      >> 【結果予測】  : ボタン操作がプログラムに伝わるようになります。\n"))
    }
  }

  # 2. 出力連動 (Outputs) - [New: 精度向上アップデート]
  ui_outputs <- extract_ids(ui_code, "(?:plotlyOutput|uiOutput|dataTableOutput|plotOutput|textOutput)\\s*\\(\\s*['\"]([^'\"]+)['\"]")
  server_outputs <- extract_ids(server_code, "output\\$([^\\s,()$<-]+)\\s*<-")

  cat("\n[2] チャート・出力連動 (Outputs):\n")
  for (out in ui_outputs) {
    status <- if (out %in% server_outputs) "✅ Link OK" else "❌ Orphan Output (サーバー未実装)"
    cat(sprintf("   - %-20s: %s\n", out, status))
    
    if (!(out %in% server_outputs)) {
      cat(paste0("      >> 【不具合箇所】: 出力 ID '", out, "' がサーバーで定義されていません。\n"))
      cat(paste0("      >> 【解決策】    : Server側に output$", out, " <- render...({ ... }) を追記してください。\n"))
    }
  }

  # 3. データ供給ラインの実態監査 (SOP: 存在チェックだけでなく、中身を計量)
  cat("\n[3] データ供給ラインの実態監査:\n")
  src_dir <- if(exists("CSV_SOURCE")) CSV_SOURCE else file.path(getwd(), "tests", "test-data")
  if (dir.exists(src_dir)) {
    files <- list.files(src_dir, pattern = "\\.csv$")
    if (length(files) > 0) {
      cat(sprintf("   - 供給フォルダ: ✅ 存在 (%s)\n", src_dir))
      cat(sprintf("   - 検出データ数: ✅ %d 件のCSVを検知\n", length(files)))
    } else {
      cat(sprintf("   - 供給フォルダ: ⚠️ 存在しますが、CSVが0件です (%s)\n", src_dir))
      cat("      >> 【不具合】: フォルダはありますが、読み込むべきデータが空です。\n")
    }
  } else {
    cat(sprintf("   - 供給フォルダ: ❌ 不在 (%s)\n", src_dir))
  }
  cat("\n----------------------------------\n")
}
