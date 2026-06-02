# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R
# ==============================================================================
# ElliottWave Pro: 基盤設定ファイル
# ==============================================================================
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)
library(DT)
library(shinycssloaders)
library(future)

# 高速化並列エンジンの開通
plan(multisession)

# 物理モジュールの読み込み
source("R/load_data.R")
source("R/wave_logic.R")
source("R/audit.R")

# 共通関数：履歴管理
push_drawing_history <- function(undo_s, redo_s, current) {
  undo_s(c(list(current), undo_s()))
  redo_s(list())
}

apply_undo <- function(undo_s, redo_s, current) {
  if (length(undo_s()) == 0) return(current())
  redo_s(c(list(current()), redo_s()))
  new_state <- undo_s()[[1]]
  undo_s(undo_s()[-1])
  return(new_state)
}

apply_redo <- function(undo_s, redo_s, current) {
  if (length(redo_s()) == 0) return(current())
  undo_s(c(list(current()), redo_s()))
  new_state <- redo_s()[[1]]
  redo_s(redo_s()[-1])
  return(new_state)
}