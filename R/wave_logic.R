# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/R/wave_logic.R
calculate_elliott_labels <- function(df, zz_points) {
  p_idx <- which(!is.na(zz_points))
  if (length(p_idx) < 2) return(NULL)
  p_val <- zz_points[p_idx]
  log_p <- log(p_val)
  diffs <- abs(diff(log_p))
  num_seg <- length(diffs)
  labels <- character(length(p_idx))
  
  is_impulse_structure <- function(s_list, p_list) {
    if (length(s_list) < 4) return(FALSE)
    if (p_list[3] <= p_list[1] && p_list[2] > p_list[1]) return(FALSE)
    if (p_list[3] >= p_list[1] && p_list[2] < p_list[1]) return(FALSE)
    is_overlap <- (p_list[5] < p_list[2] && p_list[5] > p_list[4]) || 
      (p_list[5] > p_list[2] && p_list[5] < p_list[4])
    if (s_list[3] < s_list[1] && s_list[3] < s_list[min(length(s_list), 5)]) return(FALSE)
    return(TRUE)
  }
  
  if (num_seg >= 9) {
    s3_int <- diffs[3:6]; p3_int <- p_val[3:7]
    if (is_impulse_structure(s3_int, p3_int)) {
      labels[1:10] <- c("", "1", "2", "3-1", "3-2", "3-3", "3-4", "3-5", "4", "5")
    } else {
      labels[1:10] <- c("", "1-1", "1-2", "1-3", "1-4", "1-5", "2", "3", "4", "5")
    }
  } else if (num_seg >= 4) {
    if (is_impulse_structure(diffs[1:4], p_val[1:5])) {
      labels[1:6] <- c("", "1", "2", "3", "4", "5")
    }
  }
  
  if (all(labels == "")) {
    retrace_b <- if(num_seg >= 2) diffs[2] / diffs[1] else 0
    if (retrace_b < 0.618) {
      labels[1:min(3, length(p_idx))] <- c("a(5)", "b(3)", "c(5)")[1:min(3, length(p_idx))]
    } else {
      labels[1:min(3, length(p_idx))] <- c("a(3)", "b(3)", "c(5)")[1:min(3, length(p_idx))]
    }
  }
  
  active_indices <- which(labels != "")
  if (length(active_indices) > 0) {
    last_idx <- max(active_indices)
    labels[last_idx] <- paste0(labels[last_idx], "?")
  }
  res <- data.frame(idx = p_idx, price = p_val, label = labels, stringsAsFactors = FALSE)
  return(res[res$label != "", ])
}