# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/app.R

# (server関数内のUI生成リアクティブを強化)
# output$date_picker_ui <- renderUI({
#   # raw_data()がエラーで止まっても、UI全体を道連れにしないためのガード
#   df_res <- tryCatch({ raw_data() }, error = function(e) NULL)
#   if (is.null(df_res)) return(helpText("⚠️ 供給不備により設定不可"))
#   
#   dt <- df_res$datetime_posix[1]
#   tagList(
#     dateInput("start_date", "開始基準日", value = as.Date(dt)),
#     selectInput("start_hour", "時", sprintf("%02d", 0:23), format(dt, "%H"))
#   )
# })