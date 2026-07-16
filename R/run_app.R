#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/run_app.R
#' Shinyアプリを起動する
#'
#' @return NULL
#' @export
run_app <- function() {
  app_dir <- system.file("shiny", package = "ElliottWavePro")
  shiny::runApp(app_dir, display.mode = "normal")
}

