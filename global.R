# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)
library(DT)

# 物理パスの起点をここで一箇所に固定
base_dir <- "C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System"
setwd(base_dir)

# 分割された部品の読み込み
source(file.path(base_dir, "R", "load_data.R"))
source(file.path(base_dir, "R", "wave_logic.R"))
source(file.path(base_dir, "R", "audit.R"))

options(shiny.maxRequestSize = 500 * 1024^2)
message("🚀 [READY] 覚書に基づき、独立したモジュール構成で起動しました")