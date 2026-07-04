# R/global_variables.R
# パッケージチェック時の列名誤認識（無視していいもの）をここにすべて隔離して絞り込みます

if(getRversion() >= "2.15.1") {
  utils::globalVariables(c(
    # データフレームの列名
    "DateTime", "High", "Low", "datetime_posix", "open", "close",
    "O2", "H2", "L2", "C2", "rsi", "zz1", "zz2",
    "始値", "高値", "安値", "終値",
    
    # パッケージのインポート漏れ扱いになっている関数名
    "%>%", ".", "NS", "actionButton", "add_annotations", "add_lines", 
    "add_markers", "add_segments", "capture.output", "config", 
    "eventReactive", "event_register", "first", "head", "hr", 
    "last", "layout", "median", "moduleServer", "plot_ly", 
    "read.csv", "renderTable", "req", "tableOutput", "tagList", 
    "tail", "textInput"
  ))
}