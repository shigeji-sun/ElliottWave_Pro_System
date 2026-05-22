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
    matches <- gregexpr(pattern, code)
    if (matches[[1]][1] == -1) return(character(0))
    found <- regmatches(code, matches)[[1]]
    ids <- sapply(found, function(x) {
      m <- regexec(pattern, x)
      if (m[[1]][1] == -1) return(NA)
      res <- regmatches(x, m)[[1]]
      res[length(res)] # 最後のキャプチャグループを取得
    })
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

  # 2. JS同期信号
  ui_js_inputs <- extract_ids(ui_code, "Shiny\\.setInputValue\\s*\\(\\s*['\"]([^'\"]+)['\"]")
  cat("\n[2] JS同期信号 (JS -> Server):\n")
  for (js_in in ui_js_inputs) {
    is_used <- (js_in %in% server_obs) || grepl(paste0("input\\$", js_in, "([\\s,()$]|$)"), server_code)
    status <- if (is_used) "✅ Sync OK" else "⚠️ Missing Receiver"
    cat(sprintf("   - %-20s: %s\n", js_in, status))
  }
  cat("\n----------------------------------\n")
}
