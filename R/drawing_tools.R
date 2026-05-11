# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/drawing_tools.R
# ElliottWave Pro 描画・視認性拡張エンジン (v1.0)

# --- 履歴管理スタック (Undo/Redo) ---

# 履歴の保存 (Undo用)
push_drawing_history <- function(undo_stack, redo_stack, current_shapes) {
  new_stack <- c(list(current_shapes), undo_stack())
  if (length(new_stack) > 30) new_stack <- new_stack[1:30]
  undo_stack(new_stack)
  redo_stack(list()) # 新規操作時はRedoをクリア
}

# Undo実行
apply_undo <- function(undo_stack, redo_stack, current_shapes_val) {
  if (length(undo_stack()) == 0) return(current_shapes_val())
  
  # 現在の状態をRedoへ
  redo_stack(c(list(current_shapes_val()), redo_stack()))
  
  # Undoスタックから復元
  prev <- undo_stack()[[1]]
  undo_stack(undo_stack()[-1])
  current_shapes_val(prev)
  
  return(prev)
}

# Redo実行
apply_redo <- function(undo_stack, redo_stack, current_shapes_val) {
  if (length(redo_stack()) == 0) return(current_shapes_val())
  
  # 現在の状態をUndoへ
  undo_stack(c(list(current_shapes_val()), undo_stack()))
  
  # Redoスタックから復元
  next_s <- redo_stack()[[1]]
  redo_stack(redo_stack()[-1])
  current_shapes_val(next_s)
  
  return(next_s)
}

# --- 視認性改善ロジック (将来予測マージン) ---

# 未来予測用の空白期間を計算する関数
# df: データフレーム, n_future: 空白にする本数
calculate_future_range <- function(df, n_future = 20) {
  req(df)
  times <- df$DateTime
  dt <- median(diff(times), na.rm = TRUE)
  
  last_time <- tail(times, 1)
  future_end <- last_time + (dt * n_future)
  
  return(c(last_time, future_end))
}
