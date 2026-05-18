# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/ui_diagnose.R
# ==============================================================================
# ElliottWave Pro システム: UI/Server 構成整合性診断スクリプト
# ==============================================================================

cat("\n=== DebugTool7 UI構成診断 開始 ===\n")

# 1. 診断対象の定義（現在のプロジェクトルートにある本体ファイルを指します）
base_dir <- "."
target_ui <- file.path(base_dir, "ui.R")
target_server <- file.path(base_dir, "server.R")

# 2. ファイル存在確認
cat("\n[1] ファイル存在確認:\n")
cat(" - UIファイル    :", target_ui, " -> ", file.exists(target_ui), "\n")
cat(" - SERVERファイル:", target_server, " -> ", file.exists(target_server), "\n")

# 3. 構文チェック
cat("\n[2] UIファイル構文チェック:\n")
ui_check <- tryCatch({ parse(target_ui); cat(" ✅ UI構文チェック OK\n"); TRUE }, 
                     error = function(e) { cat(" ❌ UI構文エラー:", e$message, "\n"); FALSE })

cat("\n[3] SERVERファイル構文チェック:\n")
server_check <- tryCatch({ parse(target_server); cat(" ✅ SERVER構文チェック OK\n"); TRUE }, 
                         error = function(e) { cat(" ❌ SERVER構文エラー:", e$message, "\n"); FALSE })

# 4. 主要ロジックの存在確認
if (ui_check && server_check) {
  cat("\n[4] 主要ロジックの存在確認:\n")
  ui_code <- readLines(target_ui, warn = FALSE)
  server_code <- readLines(target_server, warn = FALSE)
  
  has_tri_ui <- any(grepl("js_add_triangle", ui_code))
  has_tri_sv <- any(grepl("js_add_triangle", server_code))
  
  cat(" - 三角形描画ロジック (UI/Server):", has_tri_ui, "/", has_tri_sv, "\n")
  if (has_tri_ui != has_tri_sv) cat("   ⚠️ 警告: 三角形のロジックが UI と Server で同期していません！\n")
  # 5. 変数定義チェック (ui / server)
  cat("\n[5] 変数定義チェック (ui/server):\n")
  has_ui_var <- any(grepl("^ui\\s*(<-|=)", ui_code))
  has_sv_var <- any(grepl("^server\\s*(<-|=)", server_code))
  
  cat(" - 'ui' 変数の定義     :", if(has_ui_var) "✅ OK" else "❌ 欠落", "\n")
  cat(" - 'server' 変数の定義 :", if(has_sv_var) "✅ OK" else "❌ 欠落", "\n")
  
  if (!has_ui_var || !has_sv_var) {
    cat("   ⚠️ 警告: app.R から呼び出すための変数名 (ui/server) が定義されていません。\n")
  }
}

cat("\n=== 診断終了 ===\n")