#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/同一ファイル名廃止.R
#同一ファイル名廃止
local({
  # 💡 物理絶対パスの定義
  PKG_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
  
  cat("=== 🛡️ [同一パッケージ内・重複ファイル名廃止処理始動] ===\n")
  
  root_app <- file.path(PKG_DIR, "app.R")
  inst_app <- file.path(PKG_DIR, "inst/shiny/app.R")
  
  # 1. ルート直下の app.R (混乱の元) を完全に物理削除
  if (file.exists(root_app)) {
    file.remove(root_app)
    cat("[✓ 廃止成功]: ルート直下の重複ファイル 'app.R' を完全に削除しました。\n")
  } else {
    cat("[✓ 確認]: ルート直下に重複する 'app.R' は存在しませんでした。\n")
  }
  
  # 2. inst/shiny/app.R が存在していることを厳格に確認
  if (file.exists(inst_app)) {
    cat(sprintf("[✓ 一元管理確定]: 動作ファイルは '%s' のみに統一されました。\n", inst_app))
  } else {
    cat("[⚠️ 警告]: 起動用ファイルが inst/shiny/ 配下に見つかりません。直ちに再配置が必要です。\n")
  }
  
  cat("=== 🛡️ [重複ファイル名の廃止および物理一元化が完了しました] ===\n")
})

################実行結果          ###########
# > #同一ファイル名廃止
#   > local({
#     +   # 💡 物理絶対パスの定義
#       +   PKG_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
#       +   
#         +   cat("=== 🛡️ [同一パッケージ内・重複ファイル名廃止処理始動] ===\n")
#       +   
#         +   root_app <- file.path(PKG_DIR, "app.R")
#         +   inst_app <- file.path(PKG_DIR, "inst/shiny/app.R")
#         +   
#           +   # 1. ルート直下の app.R (混乱の元) を完全に物理削除
#           +   if (file.exists(root_app)) {
#             +     file.remove(root_app)
#             +     cat("[✓ 廃止成功]: ルート直下の重複ファイル 'app.R' を完全に削除しました。\n")
#             +   } else {
#               +     cat("[✓ 確認]: ルート直下に重複する 'app.R' は存在しませんでした。\n")
#               +   }
#         +   
#           +   # 2. inst/shiny/app.R が存在していることを厳格に確認
#           +   if (file.exists(inst_app)) {
#             +     cat(sprintf("[✓ 一元管理確定]: 動作ファイルは '%s' のみに統一されました。\n", inst_app))
#             +   } else {
#               +     cat("[⚠️ 警告]: 起動用ファイルが inst/shiny/ 配下に見つかりません。直ちに再配置が必要です。\n")
#               +   }
#         +   
#           +   cat("=== 🛡️ [重複ファイル名の廃止および物理一元化が完了しました] ===\n")
#         + })
# === 🛡️ [同一パッケージ内・重複ファイル名廃止処理始動] ===
#   [✓ 確認]: ルート直下に重複する 'app.R' は存在しませんでした。
# [✓ 一元管理確定]: 動作ファイルは 'C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/inst/shiny/app.R' のみに統一されました。
# === 🛡️ [重複ファイル名の廃止および物理一元化が完了しました] ===