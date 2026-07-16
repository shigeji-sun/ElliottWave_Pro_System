#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/フォルダ位置、更新日時、ファイルサイズをくコンソール上に一括出力する.R
local({
  # 💡 探索対象とするパッケージの物理絶対パスを一元定義（位置ズレ・相対パスを完全排除）
  PKG_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
  
  # 検索対象とするファイル名（完全一致）
  target_filenames <- c("app.R", "ui.R", "server.R")
  
  cat("=== 🛡️ [Windows絶対パス直撃：同一ファイル名・再帰的検索エンジン始動] ===\n")
  cat(sprintf("探索基点ディレクトリ: %s\n\n", PKG_DIR))
  
  if (!dir.exists(PKG_DIR)) {
    stop("指定された物理絶対パスが存在しません。パスに誤りがないかご確認ください。")
  }
  
  # 1. 指定ディレクトリ以下のすべてのファイルを再帰的（recursive = TRUE）にフルパスで取得
  all_files <- list.files(PKG_DIR, full.names = TRUE, recursive = TRUE, all.files = TRUE)
  
  # 2. ファイル名部分のみを取り出し、対象のファイル名と一致するものを抽出
  matched_paths <- all_files[basename(all_files) %in% target_filenames]
  
  if (length(matched_paths) == 0) {
    cat("➔ [結果]: 指定されたファイル（app.R, ui.R, server.R）は検出されませんでした。\n")
  } else {
    cat(sprintf("➔ [検出]: 合計 %d 件の同名ファイルが特定されました。\n\n", length(matched_paths)))
    
    # 3. 検出されたファイルの物理詳細情報（タイムスタンプ・サイズ）を取得してデータフレーム化
    file_details <- lapply(matched_paths, function(path) {
      info <- file.info(path)
      
      # どの階層にいるか見やすくするため、基点パス以降の相対位置を抽出
      rel_path <- gsub(paste0(PKG_DIR, "/"), "", path, fixed = TRUE)
      
      data.frame(
        ファイル名   = basename(path),
        配置フォルダ = dirname(rel_path),
        更新日時     = format(info$mtime, "%Y-%m-%d %H:%M:%S"),
        サイズ_Byte  = info$size,
        絶対パス     = path,
        stringsAsFactors = FALSE
      )
    })
    
    summary_df <- do.call(rbind, file_details)
    
    # 4. コンソールへ綺麗に整形して出力
    print(summary_df, right = FALSE)
  }
  cat("\n=== 🛡️ [ファイル再帰的検索が正常に終了しました] ===\n")
})


############実行結果#############
# > local({
#   +     # 💡 探索対象とするパッケージの物理絶対パスを一元定義（位置ズレ・相対パスを完全排除）
#     +     PKG_DIR <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
#     +     
#       +     # 検索対象とするファイル名（完全一致）
#       +     target_filenames <- c("app.R", "ui.R", "server.R")
#       +     
#         +     cat("=== 🛡️ [Windows絶対パス直撃：同一ファイル名・再帰的検索エンジン始動] ===\n")
#       +     cat(sprintf("探索基点ディレクトリ: %s\n\n", PKG_DIR))
#       +     
#         +     if (!dir.exists(PKG_DIR)) {
#           +         stop("指定された物理絶対パスが存在しません。パスに誤りがないかご確認ください。")
#           +     }
#       +     
#         +     # 1. 指定ディレクトリ以下のすべてのファイルを再帰的（recursive = TRUE）にフルパスで取得
#         +     all_files <- list.files(PKG_DIR, full.names = TRUE, recursive = TRUE, all.files = TRUE)
#         +     
#           +     # 2. ファイル名部分のみを取り出し、対象のファイル名と一致するものを抽出
#           +     matched_paths <- all_files[basename(all_files) %in% target_filenames]
#           +     
#             +     if (length(matched_paths) == 0) {
#               +         cat("➔ [結果]: 指定されたファイル（app.R, ui.R, server.R）は検出されませんでした。\n")
#               +     } else {
#                 +         cat(sprintf("➔ [検出]: 合計 %d 件の同名ファイルが特定されました。\n\n", length(matched_paths)))
#                 +         
#                   +         # 3. 検出されたファイルの物理詳細情報（タイムスタンプ・サイズ）を取得してデータフレーム化
#                   +         file_details <- lapply(matched_paths, function(path) {
#                     +             info <- file.info(path)
#                     +             
#                       +             # どの階層にいるか見やすくするため、基点パス以降の相対位置を抽出
#                       +             rel_path <- gsub(paste0(PKG_DIR, "/"), "", path, fixed = TRUE)
#                       +             
#                         +             data.frame(
#                           +                 ファイル名   = basename(path),
#                           +                 配置フォルダ = dirname(rel_path),
#                           +                 更新日時     = format(info$mtime, "%Y-%m-%d %H:%M:%S"),
#                           +                 サイズ_Byte  = info$size,
#                           +                 絶対パス     = path,
#                           +                 stringsAsFactors = FALSE
#                           +             )
#                       +         })
#                   +         
#                     +         summary_df <- do.call(rbind, file_details)
#                     +         
#                       +         # 4. コンソールへ綺麗に整形して出力
#                       +         print(summary_df, right = FALSE)
#                     +     }
#           +     cat("\n=== 🛡️ [ファイル再帰的検索が正常に終了しました] ===\n")
#           + })
# === 🛡️ [Windows絶対パス直撃：同一ファイル名・再帰的検索エンジン始動] ===
#   探索基点ディレクトリ: C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System
# 
# ➔ [検出]: 合計 3 件の同名ファイルが特定されました。
# 
# ファイル名 配置フォルダ   更新日時           サイズ_Byte   絶対パス                                                                         
# 1 app.R      inst/shiny   2026-07-14 16:51:54  472        C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/inst/shiny/app.R   
# 2 server.R   inst/shiny   2026-07-14 16:53:40 2984        C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/inst/shiny/server.R
# 3 ui.R       inst/shiny   2026-07-14 16:54:57 5672        C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/inst/shiny/ui.R    
# 
# === 🛡️ [ファイル再帰的検索が正常に終了しました] ===
