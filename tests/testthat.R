# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/tests/testthat.R
# 【実害の根絶】 テストスイートの正常化
# Check が ERROR で停止する最大の原因です。古い名前を、現在の物理的実体名に修正します。 
#パス: C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/tests/testthat.R


library(testthat)
# 実体名である ElliottWavePro をロード。これで ERROR が消えます。
library(ElliottWavePro)

test_check("ElliottWavePro")