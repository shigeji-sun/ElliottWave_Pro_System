# R/module_search.R (資産継承・UI規格適合版)
library(shiny)

# UI窓口の定義
moduleSearchUI <- function(id) {
  ns <- NS(id)
  tagList(
    textInput(ns("keyword"), "検索キーワード (正規表現可)", ""),
    actionButton(ns("do_search"), "🔍 検索実行"),
    hr(),
    tableOutput(ns("search_results"))
  )
}

# サーバーロジックの定義
moduleSearchServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    results <- eventReactive(input$do_search, {
      req(input$keyword)
      # プロジェクト内のファイルを検索
      files <- list.files(getwd(), pattern = "\\.R$|\\.csv$", recursive = TRUE, full.names = TRUE)
      found <- list()
      for(f in files) {
        content <- try(readLines(f, warn = FALSE), silent = TRUE)
        if(any(grepl(input$keyword, content))) {
          found[[length(found) + 1]] <- data.frame(File = basename(f), Path = f)
        }
      }
      do.call(rbind, found)
    })
    output$search_results <- renderTable({ results() })
  })
}
