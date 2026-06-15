# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/security_check.R
library(tools)

# 監視対象ファイルの定義
GET_TARGET_FILES <- function() {
  r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE)
  mod_files <- list.files("modules", pattern = "\\.R$", full.names = TRUE)
  app_files <- c("app.R", "global.R")
  app_files <- app_files[file.exists(app_files)]
  return(c(r_files, mod_files, app_files))
}

# 現在の状態を「承認済み状態」として登録する関数
EW_init_security <- function() {
  targets <- GET_TARGET_FILES()
  if (length(targets) == 0) {
    message("❌ 監視対象ファイルが見つかりません。")
    return(NULL)
  }
  signatures <- tools::md5sum(targets)
  saveRDS(signatures, ".file_signatures.rds")
  message("✅ [セキュリティ初期化完了] 現在の全ファイル状態を署名登録しました。")
  message(sprintf("   対象ファイル数: %d 件", length(targets)))
}

# 外部からの改ざん・未承認の変更がないか検証する関数
EW_check_security <- function() {
  if (!file.exists(".file_signatures.rds")) {
    message("⚠️ 署名ファイル (.file_signatures.rds) が見つかりません。")
    message("   EW_init_security() を実行して、先に初期設定を行ってください。")
    return(FALSE)
  }
  approved <- readRDS(".file_signatures.rds")
  current_targets <- GET_TARGET_FILES()
  current <- tools::md5sum(current_targets)
  tampered <- FALSE
  
  for (f in names(approved)) {
    if (!f %in% names(current)) {
      message(sprintf("🚨 [警告: ファイル紛失] 登録されていたファイルが削除されています: %s", f))
      tampered <- TRUE
    } else if (approved[f] != current[f]) {
      mtime <- file.info(f)$mtime
      message(sprintf("🚨 [警告: 改ざん検知] ファイルの内容が変更されています: %s (最終更新: %s)", f, mtime))
      tampered <- TRUE
    }
  }
  new_files <- setdiff(names(current), names(approved))
  if (length(new_files) > 0) {
    for (f in new_files) {
      message(sprintf("🚨 [警告: 未承認ファイル追加] 監視対象フォルダ内に見覚えのないファイルが追加されています: %s", f))
    }
    tampered <- TRUE
  }
  if (!tampered) {
    message("🛡️ [完全性検査: 合格] すべてのファイルは承認時の状態と100%一致しています（変更なし）。")
    return(TRUE)
  } else {
    message("❌ [セキュリティ警告] 意図しないコード操作が検出されました！上記のファイルを確認してください。")
    return(FALSE)
  }
}