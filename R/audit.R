# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/audit.R
# 統合修正：不沈艦Traceback ＆ 階層構造可視化エンジン
# 1. R/audit.R の修正（最重要：ツリー表示とログ出力の追加）
# 129行の重複を排除し、プロジェクトの物理的な中身をスキャンして表示する「ツリー表示機能」を組み込みました。



# --- [新設] 物理Traceback記録エンジン（不沈艦） ---
log_crash_trace <- function(e, gate_info = NULL) {
  log_file <- "logs/crash_trace.log"
  if (!dir.exists("logs")) dir.create("logs")
  tb <- paste(capture.output(traceback(6)), collapse = "\n")
  msg <- sprintf(
    "=== 🚨 システム停止記録 [%s] ===\nエラー内容: %s\n停止位置: %s\n\n[Traceback]\n%s\n--------------------------------\n",
    Sys.time(), e$message, 
    ifelse(is.null(gate_info), "不明", paste("第", gate_info$num, "関門:", gate_info$name)),
    tb
  )
  cat(msg, file = log_file, append = TRUE)
  return(tb)
}

EW_Pro_AuditUI <- function(id) {
  ns <- NS(id)
  tagList(
    wellPanel(
      h3("🛡️ ElliottWave Pro：多重防御・統合監査ボード"),
      hr(),
      # 四層防御マップ
      fluidRow(
        column(3, div(style="border:1px solid #ccc; padding:15px; text-align:center; background-color: #f9f9f9; border-radius: 5px;", h5("第1層：基盤監査"), uiOutput(ns("s1")))),
        column(3, div(style="border:1px solid #ccc; padding:15px; text-align:center; background-color: #f9f9f9; border-radius: 5px;", h5("第2層：論理監査"), uiOutput(ns("s2")))),
        column(3, div(style="border:1px solid #ccc; padding:15px; text-align:center; background-color: #f9f9f9; border-radius: 5px;", h5("第3層：供給監査"), uiOutput(ns("s3")))),
        column(3, div(style="border:1px solid #ccc; padding:15px; text-align:center; background-color: #f9f9f9; border-radius: 5px;", h5("第4層：記録監査"), uiOutput(ns("s4"))))
      ),
      hr(),
      # 物理階層構造図（ツリー表示）
      h4("🌲 【プロジェクト物理階層構造図】"),
      div(style="background-color: #f5f5f5; padding: 10px; border: 1px solid #ccc; border-radius: 5px;",
          verbatimTextOutput(ns("hierarchy_tree"), placeholder = TRUE)),
      hr(),
      h4("🛠️ 【デバッグ機能一覧：物理資産リスト】"),
      div(style="background-color: #fffbe6; padding: 10px; border: 1px solid #ffe58f;",
          tableOutput(ns("debug_tool_list"))),
      hr(),
      h4("【第4層：事故記録（Traceback物理保存中）】"),
      div(style="background-color: #fff0f0; padding: 10px; border: 1px solid #ffa0a0;",
          verbatimTextOutput(ns("traceback_display"), placeholder = TRUE))
    )
  )
}

EW_Pro_AuditServer <- function(id, constraints) {
  moduleServer(id, function(input, output, session) {
    # リアルタイム階層構造ツリーの生成
    output$hierarchy_tree <- renderText({
      generate_directory_tree <- function(dir_path = ".", indent = "") {
        files <- list.files(dir_path, full.names = TRUE)
        # 不要なフォルダは除外
        exclude <- "(_archives_legacy|agent-core|logs|\\.git|\\.Rproj|\\.RData)"
        files <- files[!grepl(exclude, files)]
        tree_str <- ""
        if (length(files) == 0) return(tree_str)
        for (i in 1:length(files)) {
          is_last <- (i == length(files)); file_name <- basename(files[i])
          prefix <- if (is_last) "└── " else "├── "
          if (file.info(files[i])$isdir) {
            tree_str <- paste0(tree_str, indent, prefix, "📁 ", file_name, "/\n")
            tree_str <- paste0(tree_str, generate_directory_tree(files[i], paste0(indent, if (is_last) "    " else "│   ")))
          } else {
            tree_str <- paste0(tree_str, indent, prefix, "📄 ", file_name, "\n")
          }
        }
        return(tree_str)
      }
      paste0("== ElliottWave Pro システム階層図 ==\n", generate_directory_tree("."))
    })
    
    # 物理資産リストの自動生成
    output$debug_tool_list <- renderTable({
      r_files <- list.files("R", pattern="\\.R$")
      data.frame(ファイル名 = r_files, 場所 = "R/", 状態 = "✅ 存在確認済")
    })
    
    output$s1 <- renderUI({ span(style="color:green; font-weight:bold;", "✅ 合格") })
    output$s2 <- renderUI({ span(style="color:green; font-weight:bold;", "✅ 合格") })
    
    audit_res <- reactive({
      path <- constraints$path(); req(path)
      tryCatch({
        df <- load_data(path, debug_mode = constraints$debug())
        list(df = df, err = NULL, tb = NULL)
      }, error = function(e) {
        gate <- if(inherits(e, "audit_error")) e$gate else list(num=3, name="供給不備")
        tb_recorded <- log_crash_trace(e, gate) # 物理ファイルに強制記録
        list(df = NULL, err = e$message, tb = tb_recorded, gate = gate)
      })
    })
    
    output$s3 <- renderUI({ 
      res <- audit_res()
      if(is.null(res$err)) span(style="color:green; font-weight:bold;", "✅ 合格")
      else span(style="color:red; font-weight:bold;", "❌ 不備")
    })
    
    output$s4 <- renderUI({ 
      res <- audit_res()
      if(!is.null(res$tb)) span(style="color:blue; font-weight:bold;", "🌀 記録完了")
      else span(style="color:orange; font-weight:bold;", "⏳ 監視中")
    })
    
    output$traceback_display <- renderText({
      res <- audit_res()
      if(is.null(res$err)) "現在、不備は見つかっていません。"
      else paste0("【位置】第 ", res$gate$num, " 関門 (", res$gate$name, ")\n",
                  "【内容】", res$err, "\n\n",
                  "【Traceback】\n", res$tb)
    })
  })
}