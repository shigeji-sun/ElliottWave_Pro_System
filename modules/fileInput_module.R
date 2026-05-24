# modules/fileInput_module.R
library(shiny)

fileInputUI <- function(id) {
  ns <- NS(id)
  fileInput(ns("file"), "CSVファイル選択", accept=".csv")
}

fileInputServer <- function(id, round_unit_reactive) {
  moduleServer(id, function(input, output, session) {
    reactive({
      req(input$file)
      unit <- round_unit_reactive()
      
      # 読み込み・集計・保存を一括実行
      data <- load_data(input$file$datapath, round_unit = unit)
      
      # 単位ごとに別ファイルとしてキャッシュ
      label <- paste0("base_", gsub(" ", "", unit))
      save_to_cache(data, label, input$file$name)
      
      attr(data, "origin_file") <- input$file$name
      attr(data, "round_unit") <- unit
      return(data)
    })
  })
}