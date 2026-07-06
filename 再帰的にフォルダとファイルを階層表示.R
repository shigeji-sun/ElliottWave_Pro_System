#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/再帰的にフォルダとファイルを階層表示.R
#######################################
# 入力項目：絶対パスを必ず入力すること
#######################################
# 再帰的にフォルダとファイルを階層表示する関数
print_tree <- function(path, prefix = "") {
  items <- list.files(path, full.names = TRUE)
  for (i in seq_along(items)) {
    item <- items[i]
    name <- basename(item)
    is_dir <- file.info(item)$isdir
    
    # 最後の要素かどうか
    last <- i == length(items)
    branch <- if (last) "└─ " else "├─ "
    
    cat(prefix, branch, name, "\n", sep = "")
    
    # フォルダなら再帰
    if (is_dir) {
      new_prefix <- paste0(prefix, if (last) "   " else "│  ")
      print_tree(item, new_prefix)
    }
  }
}
#絶対パス
# ワンポイント・アドバイス
# もし今後、手動でパスを指定するときにスペースが入ってしまうのを自動で防ぎたい場合は、 
#以下のように trimws() 関数を使ってパスを囲んでおくと安全です。
# dir_path <- trimws(" C:/Users/... ") # 自動で前後の空白を削除してくれます



dir_path <- "C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/"

# 実行
cat(dir_path, "\n")
print_tree(dir_path)


#上記実行結果
# > source("C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/再帰的にフォルダとファイルを階層表示.R")
# C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/ 
#   ├─ -p
# ├─ _archives_legacy
# │  └─ old_files
# │     ├─ EW_Pro_Server.R
# │     ├─ EW_Pro_UI.R
# │     ├─ global.R.bak
# │     ├─ load_data_old.R
# │     ├─ plotting_old.R
# │     ├─ server_main.R
# │     ├─ stats_old.R
# │     ├─ ui_main.R
# │     └─ utils_old.R
# ├─ agent-core
# │  └─ diary
# │     └─ 2026-05-03.md
# ├─ app.R
# ├─ assets
# │  └─ tree_style.css
# ├─ config
# │  ├─ config.csv
# │  └─ debug_targets.csv
# ├─ CONVERSATION_HISTORY.md
# ├─ data
# ├─ data_cache
# │  ├─ 10min.rds
# │  ├─ 15min.csv.rds
# │  ├─ 15min.rds
# │  ├─ 1min.csv.rds
# │  ├─ 1min.rds
# │  ├─ 1min_base_30min.rds
# │  ├─ 20min.csv.rds
# │  ├─ 30min.csv.rds
# │  ├─ cache_30min.rds
# │  └─ cache_none.rds
# ├─ DESCRIPTION
# ├─ drawings
# │  └─ state.rds
# ├─ ElliottWave_Pro_System.Rproj
# ├─ ElliottWave_Pro_System.Rproj.lnk
# ├─ ERROR_TRACEBACK.txt
# ├─ EW_Pro_Server.R
# ├─ EW_Pro_UI.R
# ├─ global.R
# ├─ inst
# │  ├─ launch_debugtool7.R
# │  ├─ shiny
# │  │  ├─ app.R
# │  │  ├─ server.R
# │  │  ├─ ui.R
# │  │  └─ 監査レポート_システム構造図.R
# │  └─ shiny_tree_app
# │     ├─ app_treeviewer.R
# │     ├─ server_shiny_tree.R
# │     ├─ ui_shiny_tree.R
# │     ├─ ui_shiny_tree_dashboard.R
# │     └─ ui_shiny_tree_tabview.R
# ├─ launch_Pro.R
# ├─ LICENSE
# ├─ logs
# │  ├─ Cleanup_Report.txt
# │  ├─ crash_trace.log
# │  ├─ debug_log_20260114.txt
# │  ├─ debug_log_20260115.txt
# │  ├─ debug_log_20260117.txt
# │  ├─ lint_result.csv
# │  ├─ source_trace.log
# │  ├─ startup.log
# │  ├─ startup_trace.log
# │  ├─ StructureSetup_Report.txt
# │  └─ test_result.csv
# ├─ man
# │  ├─ calculate_elliott_analysis.Rd
# │  ├─ generate_audit_data.Rd
# │  ├─ load_data.Rd
# │  ├─ log_source_trace.Rd
# │  └─ write_report.Rd
# ├─ modules
# │  ├─ cache_module.R
# │  ├─ debug_module.R
# │  ├─ EW_Pro_DebugModule_v2.R
# │  ├─ EW_Pro_OscModule_v2.R
# │  ├─ EW_Pro_PlotModule_v2.R
# │  ├─ fileInput_module.R
# │  ├─ oscillator_module.R
# │  └─ plot_module.R
# ├─ NAMESPACE
# ├─ old_scripts
# │  ├─ app_old.R
# │  ├─ check_all_Rscripts.R
# │  ├─ copy_and_check.R
# │  ├─ copy_and_check_run.R
# │  ├─ create_estimate_complete.R
# │  ├─ create_estimate_complete_v7.R
# │  ├─ create_estimate_complete_v9.R
# │  ├─ create_estimate_complete_v9_1.R
# │  ├─ create_estimate_complete_v9_10.R
# │  ├─ create_estimate_complete_v9_10_writexl.R
# │  ├─ create_estimate_complete_v9_12_writexl.R
# │  ├─ create_estimate_complete_v9_13_final.R
# │  ├─ create_estimate_complete_v9_13_writexl_final.R
# │  ├─ create_estimate_complete_v9_14_full.R
# │  ├─ create_estimate_complete_v9_15.R
# │  ├─ create_estimate_complete_v9_15_fix.R
# │  ├─ create_estimate_complete_v9_15_full.R
# │  ├─ create_estimate_complete_v9_2.R
# │  ├─ create_estimate_complete_v9_26.R
# │  ├─ create_estimate_complete_v9_27.R
# │  ├─ create_estimate_complete_v9_3.R
# │  ├─ create_estimate_complete_v9_4.R
# │  ├─ create_estimate_complete_v9_5.R
# │  ├─ create_estimate_complete_v9_5_fixed.R
# │  ├─ create_estimate_complete_v9_6.R
# │  ├─ create_estimate_complete_v9_7.R
# │  ├─ create_estimate_complete_v9_8.R
# │  ├─ create_estimate_complete_v9_9_fixed.R
# │  ├─ create_estimate_complete_v9_9_fixed2.R
# │  ├─ create_estimate_complete_v9_9_safe.R
# │  ├─ create_estimate_final.R
# │  ├─ debug7.Rproj
# │  ├─ debugApp_configurable.R
# │  ├─ debugApp_configurable_devtoolsFull.R
# │  ├─ debugModuleShinyApp_final.R
# │  ├─ debugModuleShinyApp_fixed.R
# │  ├─ debugModuleShinyApp_safe.R
# │  ├─ debugModuleShinyApp_verified.R
# │  ├─ debugModuleShinyApp_withDevtools.R
# │  ├─ DebugTool7 - Final Full Fixed v2.R
# │  ├─ DebugTool7.9_Step2.R
# │  ├─ DebugTool7_Cleanup.-old R
# │  ├─ DebugTool7_Cleanup.R
# │  ├─ DebugTool7_ConfigurationMap.R
# │  ├─ DebugTool7_DirectorySnapshot.R
# │  ├─ DebugTool7_Final_Backup_20260121.R
# │  ├─ DebugTool7_Final_DebugAuto.R
# │  ├─ DebugTool7_Final_DebugAuto_Fixed.R
# │  ├─ DebugTool7_Final_Full.R
# │  ├─ DebugTool7_Final_HTML.R
# │  ├─ DebugTool7_Final_Refine.R
# │  ├─ DebugTool7_Full8Tabs.R
# │  ├─ DebugTool7_Full8Tabs_Final.R
# │  ├─ DebugTool7_FullRecord.R
# │  ├─ DebugTool7_FullRecord_Lite.R
# │  ├─ DebugTool7_LintTest_Prod.R
# │  ├─ DebugTool7_LintTest_Prod_ConfigIgnore.R
# │  ├─ DebugTool7_LintTest_Trial.R
# │  ├─ DebugTool7_LintTest_v2.R
# │  ├─ DebugTool7_LintTest_v3_Fix.R
# │  ├─ DebugTool7_LintTest_v4.R
# │  ├─ DebugTool7_LintTest_v5.R
# │  ├─ DebugTool7_LintTest_v6.R
# │  ├─ DebugTool7_LintTest_v7.R
# │  ├─ DebugTool7_LintTest_v7_9.R
# │  ├─ DebugTool7_LintTest_v7_Alpha.R
# │  ├─ DebugTool7_LintTest_v7_Working.R
# │  ├─ DebugTool7_LintTest_v8.R
# │  ├─ DebugTool7_LintTest_v8_1.R
# │  ├─ DebugTool7_RunLog.txt
# │  ├─ DebugTool7_RunReport.txt
# │  ├─ DebugTool7_ShinyCacheViewer.R
# │  ├─ DebugTool7_Stable.R
# │  ├─ DebugTool7_StableBase.R
# │  ├─ DebugTool7_StructureCheck.R
# │  ├─ DebugTool7_StructureCompare.R
# │  ├─ DebugTool7_StructureReport.txt
# │  ├─ DebugTool7_StructureSetup_v2.R
# │  ├─ DebugTool7_StructureViewer.R
# │  ├─ DESCRIPTION.R
# │  ├─ estimate_complete.xlsx
# │  ├─ estimate_complete_v7.xlsx
# │  ├─ estimate_complete_v9.xlsx
# │  ├─ estimate_complete_v9_1.xlsx
# │  ├─ estimate_complete_v9_10.xlsx
# │  ├─ estimate_complete_v9_10_writexl.xlsx
# │  ├─ estimate_complete_v9_12_writexl.xlsx
# │  ├─ estimate_complete_v9_13_final.xlsx
# │  ├─ estimate_complete_v9_14_full.xlsx
# │  ├─ estimate_complete_v9_15.xlsx
# │  ├─ estimate_complete_v9_15_fix.xlsx
# │  ├─ estimate_complete_v9_2.xlsx
# │  ├─ estimate_complete_v9_26.xlsx
# │  ├─ estimate_complete_v9_3.xlsx
# │  ├─ estimate_complete_v9_4.xlsx
# │  ├─ estimate_complete_v9_5.xlsx
# │  ├─ estimate_complete_v9_5_fixed.xlsx
# │  ├─ estimate_complete_v9_6.xlsx
# │  ├─ estimate_complete_v9_8.xlsx
# │  ├─ estimate_nakano_20260209-1.xlsx
# │  ├─ estimate_nakano_20260209.xlsx
# │  ├─ file10e46e4c67ef.xlsx
# │  ├─ launch_debugtool7.R
# │  ├─ launch_debugtool7_test.R
# │  ├─ launch_debugtool7_test_liveReactive.R
# │  ├─ launch_treeviewer.R
# │  ├─ project_structure.R
# │  ├─ quick_run.R
# │  ├─ R Markdown 用フローチャートサンプル.Rmd
# │  ├─ server_test.R
# │  ├─ StructureCompare_Report_20251228_125801.txt
# │  ├─ StructureCompare_Report_20251229_150308.txt
# │  ├─ StructureCompare_Report_20251229_152210.txt
# │  ├─ test_bash.txt
# │  ├─ test_dir
# │  │  ├─ app_old.R
# │  │  ├─ copy_and_check.R
# │  │  ├─ copy_and_check_run.R
# │  │  ├─ debugApp_configurable.R
# │  │  ├─ debugApp_configurable_devtoolsFull.R
# │  │  ├─ debugApp_DeepTrace.R
# │  │  ├─ debugModuleShinyApp_final.R
# │  │  ├─ debugModuleShinyApp_fixed.R
# │  │  ├─ debugModuleShinyApp_safe.R
# │  │  ├─ debugModuleShinyApp_verified.R
# │  │  ├─ debugModuleShinyApp_withDevtools.R
# │  │  ├─ DebugTool7_Cleanup.R
# │  │  ├─ DebugTool7_ConfigurationMap.R
# │  │  ├─ DebugTool7_DeepTrace_SafeTrace.R
# │  │  ├─ DebugTool7_DirectorySnapshot.R
# │  │  ├─ DebugTool7_FullRecord.R
# │  │  ├─ DebugTool7_FullRecord_Lite.R
# │  │  ├─ DebugTool7_ShinyCacheViewer.R
# │  │  ├─ DebugTool7_StructureCheck.R
# │  │  ├─ DebugTool7_StructureCompare.R
# │  │  ├─ DebugTool7_StructureSetup_v2.R
# │  │  ├─ DebugTool7_StructureViewer.R
# │  │  ├─ debugTool7_VersionPolicy.R
# │  │  ├─ launch_treeviewer.R
# │  │  ├─ sample1.R
# │  │  ├─ sample2.R
# │  │  ├─ test_sample.R
# │  │  └─ ディレクトリ構成（完全版）.R
# │  ├─ test_drawing_standard.R
# │  ├─ test_heredoc.txt
# │  ├─ test_heredoc_bash.txt
# │  ├─ test_hex.txt
# │  ├─ test_hex_jp.txt
# │  ├─ test_jp.txt
# │  ├─ test_line.R
# │  ├─ test_output.xlsx
# │  ├─ test_printf.txt
# │  ├─ test_sample.R
# │  └─ test_workdir_2.txt
# ├─ Project_History.md
# ├─ R
# │  ├─ audit.R
# │  ├─ cache_manager.R
# │  ├─ ConditionMap.R
# │  ├─ debug_functions.R
# │  ├─ debug_source_trace.R
# │  ├─ DebugTool_Class.R
# │  ├─ drawing_tools.R
# │  ├─ EW_Pro_DrawEngine.R
# │  ├─ global_variables.R
# │  ├─ load_data.R
# │  ├─ module_auto.R
# │  ├─ module_check.R
# │  ├─ module_gitview.R
# │  ├─ module_lint.R
# │  ├─ module_search.R
# │  ├─ module_style.R
# │  ├─ module_test.R
# │  ├─ plot_candlestick.R
# │  ├─ plotting.R
# │  ├─ preprocess_data.R
# │  ├─ security_check.R
# │  ├─ stats.R
# │  ├─ ui_diagnose.R
# │  ├─ utils.R
# │  ├─ Wave_count_included.R
# │  ├─ wave_detect.R
# │  ├─ wave_detect_multi.R
# │  ├─ wave_logic.R
# │  ├─ wave_predict.R
# │  └─ wave_ratio.R
# ├─ STANDARDIZATION_MEMO.md
# ├─ STATUS.md
# ├─ system_core
# │  ├─ debug_helpers.R
# │  ├─ debug_results_snapshot.csv
# │  └─ debugTool7_VersionPolicy.R
# ├─ test_parsing.R
# ├─ tests
# │  ├─ test-data
# │  │  ├─ 10min.csv.rds
# │  │  ├─ 10min.csv_v9_utc_final.rds
# │  │  ├─ 1min.csv.rds
# │  │  ├─ 1min.csv_v4_perfect_sync.rds
# │  │  ├─ 1min.csv_v5_sorted_utc.rds
# │  │  ├─ 1min.csv_v6_utc_final.rds
# │  │  ├─ 1min.csv_v9_utc_final.rds
# │  │  ├─ 20min.csv.rds
# │  │  ├─ 30min.csv.rds
# │  │  ├─ 3min.csv.rds
# │  │  ├─ 5min.csv.rds
# │  │  ├─ 5min.csv_v9_utc_final.rds
# │  │  ├─ 60min.csv.rds
# │  │  └─ 60min.csv_v4_perfect_sync.rds
# │  ├─ testthat
# │  │  └─ test_basic.R
# │  └─ testthat.R
# ├─ user_drawings.rds
# ├─ user_texts.rds
# ├─ www
# │  ├─ custom_tree.css
# │  └─ tree.css
# ├─ キーワード検索及びジャンプ.R
# ├─ 監査ボード_階層構造出力.R
# └─ 再帰的にフォルダとファイルを階層表示.R

# 対象ディレクトリ(dir_path の文字列の先頭に不要な半角スペースが含まれています。)
# Rのファイル操作関数は、パスの先頭にスペースがあると「そういう名前のフォルダ」を探しに行ってしまうため、パスが見つからずエラーになります。改修前：「" C:/Users/user/Desktop/test8/debugTool8/Elliottwave_Pro_System/"
# 」
#

