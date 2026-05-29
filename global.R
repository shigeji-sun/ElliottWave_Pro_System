# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)
library(DT) # 監査テーブル用

# 作業ディレクトリの固定と正規化
base_dir <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
setwd(base_dir)

# 各専門モジュールの読み込み (分割構造の徹底)
source(file.path(base_dir, "R", "load_data.R"))    # データ読込・UTC同期
source(file.path(base_dir, "R", "wave_logic.R"))   # 波動計算・MTF数学同期
source(file.path(base_dir, "R", "audit.R"))        # 独立検証エンジン (devtoolsFull仕様)

# パフォーマンス設定
options(shiny.maxRequestSize = 500 * 1024^2)
message("🚀 [READY] ElliottWave Pro 統制室が覚書に従い正常起動しました")