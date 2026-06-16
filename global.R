# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/global.R
options(shiny.maxRequestSize = 500 * 1024^2)
options(plotly.max_render = 2000)

# 必要なライブラリの一括読み込み
library(shiny)
library(plotly)
library(dplyr)
library(lubridate)
library(TTR)
library(shinycssloaders) 

# 物理資産の自動読み込み (R/ フォルダ内のすべての .R を読み込む)
r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE)
lapply(r_files, source)

message("🚀 [SYSTEM READY] インフラ・ハブが全物理資産をロードしました。")