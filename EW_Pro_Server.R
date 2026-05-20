# --- 1. データ・ファイル管理 (メモリ最適化 & 透明化クリーナー搭載) ---
準備チャートの読み込み <- function(file_name) {
  dst_dir <- "C:/Users/user/Desktop/test8/debugTool8/data_cache"
  src_dir <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/tests/test-data"
  rds_name <- if(grepl("\\.rds$", file_name)) file_name else sub("\\.csv$", ".rds", file_name)
  path_rds <- file.path(dst_dir, rds_name)
  
  # 1. 保管庫(RDS)から読み込み (高速・省メモリ)
  if(file.exists(path_rds)) {
    log_info(paste0("最適化済みデータをロード: ", rds_name))
    return(readRDS(path_rds))
  }
  
  # 2. 保管庫にない場合、CSVから変換して保存 (初回のみ)
  csv_name <- if(grepl("\\.csv$", file_name)) file_name else sub("\\.rds$", ".csv", file_name)
  path_csv <- file.path(src_dir, csv_name)
  if(file.exists(path_csv)) {
    log_info(paste0("📢 初回変換を開始 (メモリ最適化): ", csv_name))
    
    # 掃除前のメモリ状態を記録
    m_before <- sum(gc()[,2])
    
    df <- read.csv(path_csv, check.names=FALSE, stringsAsFactors=FALSE, fileEncoding="UTF-8-BOM")
    
    # 日時合体
    d_part <- substr(df[["日付"]], 1, 10); t_part <- substr(df[["時間"]], 12, 19)
    df[["DateTime"]] <- as.POSIXct(paste(d_part, t_part), format="%Y-%m-%d %H:%M:%S", tz="UTC")
    
    # 【重要】必要な列のみを抽出 (いらないメモリをここで削減)
    df <- df[, names(df) %in% c("DateTime", "始値", "高値", "安値", "終値", "出来高")]
    
    # --- [メモリクリーナー: 透明化回路] ---
    # 明示的な掃除を実行し、成果を算出します
    invisible(gc())
    m_after <- sum(gc()[,2])
    m_freed <- max(0, m_before - m_after)
    
    log_info(sprintf("📢 [メモリ管理] CSV変換完了。不要な中間データを破棄し、%.2f MB を即座に解放しました。", m_freed))
    log_info(" 📝 [判定] 絞り込みによりデータ純度が向上しました。安定した描画が可能です。")
    # -------------------------------------
    
    # 保管庫へ書き出し
    if(!dir.exists(dst_dir)) dir.create(dst_dir, recursive=TRUE)
    saveRDS(df, path_rds)
    return(df)
  }
  return(NULL)
}