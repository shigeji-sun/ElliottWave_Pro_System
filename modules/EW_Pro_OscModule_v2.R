# modules/EW_Pro_OscModule_v2.R
# エリオット分析特化型モジュール (ZigZag / Fibonacci / RSI / MACD / CCI)

library(shiny)
library(plotly)
library(dplyr)
library(TTR)

# UI関数: 窓口IDを内部の出力IDと厳密に紐付け
EW_Pro_OscUI <- function(id) {
  ns <- NS(id)
  plotlyOutput(ns("osc_plot_output"))
}

# Server関数
EW_Pro_OscServer <- function(id, df_reactive, osc_reactive) {
  moduleServer(id, function(input, output, session) {
    
    output$osc_plot_output <- renderPlotly({
      df <- df_reactive()
      req(df, nrow(df) > 0)
      
      selected_oscs <- osc_reactive()
      if(length(selected_oscs) == 0) return(NULL)
      
      # 描画リストの作成
      plots <- list()
      
      for(name in selected_oscs) {
        p <- plot_ly(df, x = ~datetime)
        
        if (name == "RSI") {
          val <- TTR::RSI(df$Close)
          p <- p %>% add_lines(y = val, name = "RSI", line = list(color = 'blue'))
        } else if (name == "MACD") {
          m <- TTR::MACD(df$Close)
          p <- p %>% add_lines(y = m[,1], name = "MACD", line = list(color = 'orange'))
        } else if (name == "CCI") {
          val <- TTR::CCI(df[,c("High","Low","Close")])
          p <- p %>% add_lines(y = val, name = "CCI", line = list(color = 'purple'))
        } else if (name == "ZigZag") {
          # ZigZag計算 (5%転換)
          zz <- TTR::ZigZag(df[,c("High","Low")], change = 5, percent = TRUE)
          p <- p %>% add_lines(y = zz, name = "ZigZag", line = list(color = 'red', width = 2))
          # 頂点の抽出とカウント
          peaks <- which(!is.na(zz) & (zz != lag(zz, default = 0)))
          if(length(peaks) > 0) {
            p <- p %>% add_text(x = df$datetime[peaks], y = zz[peaks], 
                                text = seq_along(peaks), textposition = "top center", name = "Wave Count")
          }
        } else if (name == "Fibonacci") {
          h <- max(df$High, na.rm=T); l <- min(df$Low, na.rm=T); r <- h - l
          levels <- c(0, 0.236, 0.382, 0.5, 0.618, 0.786, 1)
          for(lvl in levels) {
            y_val <- l + (r * lvl)
            p <- p %>% add_segments(x = min(df$datetime), x1 = max(df$datetime), 
                                    y = y_val, y1 = y_val, 
                                    name = paste0("Fib ", lvl*100, "%"), 
                                    line = list(color = 'gray', dash = 'dot'))
          }
        }
        plots[[length(plots) + 1]] <- p
      }
      
      if(length(plots) == 0) return(NULL)
      subplot(plots, nrows = length(plots), shareX = TRUE, titleY = TRUE)
    })
  })
}
