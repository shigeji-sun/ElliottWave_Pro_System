# 目的: 3種類の検査をまとめて実行する
          # R/ 内の非 ASCII 検出
          # DESCRIPTION の簡易検査
          # .Rd の引数不一致の検査補助
# 理由: 問題箇所の把握を一度で済ませるため
# 結果: 修正対象が一覧化される

run_non_ascii_check <- TRUE
run_desc_check <- TRUE
run_rd_check <- TRUE

# 1. R/ 非ASCII
if (run_non_ascii_check) {
  is_non_ascii <- function(x) {
    raw <- charToRaw(enc2utf8(x))
    any(raw > as.raw(127))
  }
  
  r_files <- list.files("R", pattern = "\\.[Rr]$", full.names = TRUE)
  non_ascii_r_files <- character(0)
  non_ascii_details <- list()
  
  for (f in r_files) {
    txt <- tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
    if (is.null(txt)) next
    hits <- which(vapply(txt, is_non_ascii, logical(1)))
    if (length(hits) > 0) {
      non_ascii_r_files <- c(non_ascii_r_files, f)
      non_ascii_details[[f]] <- data.frame(line = hits, text = txt[hits], stringsAsFactors = FALSE)
    }
  }
  
  cat("\n=== Non-ASCII files in R/ ===\n")
  print(unique(non_ascii_r_files))
  cat("\n=== Details ===\n")
  print(non_ascii_details)
}

# 2. DESCRIPTION
if (run_desc_check && file.exists("DESCRIPTION")) {
  desc <- read.dcf("DESCRIPTION")
  desc_df <- as.data.frame(desc, stringsAsFactors = FALSE)
  get_field <- function(x) if (x %in% names(desc_df)) desc_df[[x]][1] else ""
  
  cat("\n=== DESCRIPTION fields ===\n")
  print(names(desc_df))
  cat("\n=== Imports ===\n"); cat(get_field("Imports"), "\n")
  cat("\n=== Depends ===\n"); cat(get_field("Depends"), "\n")
  cat("\n=== Suggests ===\n"); cat(get_field("Suggests"), "\n")
}

# 3. Rd
if (run_rd_check && dir.exists("man")) {
  rd_files <- list.files("man", pattern = "\\.Rd$", full.names = TRUE)
  for (f in rd_files) {
    txt <- tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
    if (is.null(txt)) next
    if (any(grepl("df|zz_vec", txt, fixed = TRUE))) {
      cat("\n=== Possible mismatch in:", f, "===\n")
      idx <- grep("df|zz_vec", txt, fixed = TRUE)
      print(data.frame(line = idx, text = txt[idx], stringsAsFactors = FALSE))
    }
  }
}
