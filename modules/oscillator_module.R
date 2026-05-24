# modules/oscillator_module.R
library(shiny)
library(TTR)
library(plotly)

oscillatorModuleServer <- function(id, df_reactive, osc_reactive) {
  moduleServer(id, function(input, output, session) {
    output$osc_output <- renderPlotly({
      df <- df_reactive()
      req(df)
      orig_file <- attr(df, "origin_file")
      unit_label <- gsub(" ", "", attr(df, "round_unit"))
      osc_list <- osc_reactive()
      req(osc_list)
      
      plots <- lapply(osc_list, function(osc_name) {
        # [再計算防止] 単位ごとのキャッシュを探す
        label <- paste0(osc_name, "_", unit_label)
        
        df_osc <- get_or_calculate(label, orig_file, function() {
          y <- df$Close
          dt <- df$datetime
          switch(osc_name,
                 "RSI" = data.frame(datetime=dt, value=RSI(y)),
                 "MACD" = {macd_val <- MACD(y); data.frame(datetime=dt, value=macd_val[,1])},
                 "Stochastic" = {stoch_val <- stoch(HLC=df[,c("High","Low","Close")]); data.frame(datetime=dt, value=stoch_val[,1])},
                 "CCI" = data.frame(datetime=dt, value=CCI(HLC=df[,c("High","Low","Close")])),
                 "Williams %R" = data.frame(datetime=dt, value=WPR(HLC=df[,c("High","Low","Close")])),
                 stop("Unknown oscillator"))
        })
        
        plot_ly(df_osc, x=~datetime, y=~value, type='scatter', mode='lines',
                line = list(width = 1, color = 'rgba(255,0,0,0.4)'), name=osc_name)
      })
      
      if(length(plots) == 0) return(NULL)
      subplot(plots, nrows = length(plots), shareX = TRUE)
    })
  })
}