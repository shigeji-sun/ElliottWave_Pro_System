<<<<<<< HEAD
# ================================================================
# ファイル: R/wave_detect.R
# 保存場所: C:/Users/user/Desktop/test8/debugTool8/R/wave_detect.R
# 概要:
#   エリオット波動解析の3フェーズを完全統合した検出モジュール。
#   ローソク足グラフ（片対数スケール）上への図化まで含む。
#
# ■ Phase 1: ZigZag波形抽出（転換点・骨格）
#   価格の極値（高値・安値の転換点）を自動検出する。
#
# ■ Phase 2+: 推進波＋修正波（全4タイプ）カウント
#   推進波: 1-2-3-4-5
#   修正波（4タイプ）:
#     Zigzag修正   → A-B-C     （鋭角型。BはAの61.8%以下）
#     Flat修正     → A-B-C     （横ばい型。BはAの90〜105%）
#     Triangle修正 → A-B-C-D-E （収束型。レンジが縮小）
#     Combination  → X-Y-Z     （複合型。2回以上の修正波が連結）
#
# ■ Phase 3: フラクタル波動統合
#   下位足と上位足の波動を階層的に統合。
#
# ■ 片対数スケール（Semi-log）
#   エリオット波動のフィボナッチ比率は「%変化」ベース。
#   yaxis = list(type = "log") を必須とする。
# ================================================================

library(dplyr)
library(plotly)


# ================================================================
# PHASE 1: ZigZag 波形抽出
# ================================================================
#
# ■ アルゴリズム
#   直前転換点からの変化率が threshold を超えた時点を
#   転換点（TOP / BOTTOM）として記録する。
#
# ■ 引数
#   df          : recover_functions.R 処理済みDF
#   threshold   : 転換検出の変動率閾値（デフォルト: 0.02 = 2%）
#   use_highlow : TRUE=(高値+安値)/2、FALSE=終値のみ
# ================================================================

detect_zigzag <- function(df,
                          threshold = 0.02,
                          use_highlow = TRUE) {
  if (!"DateTime" %in% names(df)) stop("DateTime 列が必要です。")
  if (!"終値" %in% names(df)) stop("終値 列が必要です。")

  n <- nrow(df)
  if (n < 3) {
    return(NULL)
  }

  price_high <- if (use_highlow && "高値" %in% names(df)) df$高値 else df$終値
  price_low <- if (use_highlow && "安値" %in% names(df)) df$安値 else df$終値
  price_mid <- if (use_highlow) (price_high + price_low) / 2 else df$終値

  idx <- integer(0)
  prc <- numeric(0)
  typ <- character(0)
  last_pivot <- price_mid[1]
  last_dir <- 0
  last_extreme_idx <- 1

  for (i in 2:n) {
    if (is.na(price_mid[i]) || price_mid[i] <= 0) next
    change <- (price_mid[i] - last_pivot) / last_pivot

    if (last_dir >= 0 && change <= -threshold) {
      idx <- c(idx, last_extreme_idx)
      prc <- c(prc, price_high[last_extreme_idx]) # TOPは高値を記録
      typ <- c(typ, "TOP")
      last_pivot <- price_mid[i]
      last_dir <- -1
      last_extreme_idx <- i
    } else if (last_dir <= 0 && change >= threshold) {
      idx <- c(idx, last_extreme_idx)
      prc <- c(prc, price_low[last_extreme_idx]) # BOTTOMは安値を記録
      typ <- c(typ, "BOTTOM")
      last_pivot <- price_mid[i]
      last_dir <- 1
      last_extreme_idx <- i
    } else {
      # 進行方向中の高値更新・安値更新を記録
      if (last_dir == 1 && price_high[i] > price_high[last_extreme_idx]) {
        last_pivot <- price_mid[i]
        last_extreme_idx <- i
      } else if (last_dir == -1 && price_low[i] < price_low[last_extreme_idx]) {
        last_pivot <- price_mid[i]
        last_extreme_idx <- i
      }
    }
  }

  if (length(idx) == 0) {
    return(NULL)
  }

  result <- data.frame(
    Index = idx,
    DateTime = df$DateTime[idx],
    Price = prc,
    Type = typ,
    stringsAsFactors = FALSE
  )

  message(
    "  [ZigZag] 転換点: ", nrow(result), "点",
    " (TOP:", sum(result$Type == "TOP"),
    " BOTTOM:", sum(result$Type == "BOTTOM"), ")"
  )
  return(result)
}


# ================================================================
# PHASE 2+: 推進波＋修正波（全4タイプ）構造分析
# ================================================================
#
# ■ detect_wave_structure()
#   ZigZagの節点列を走査し、各区間が
#   Impulse / Zigzag / Flat / Triangle / Combination
#   のどれに該当するかを判定する。
#
# ■ 修正波タイプ判定基準
#
#   [Zigzag修正] A-B-C
#     特徴: Bの戻し率 < 0.618（浅い戻り）
#           |C| ≈ |A|（対称性が高い）
#     色: オレンジ
#
#   [Flat修正] A-B-C
#     特徴: Bの戻し率 ≈ 0.90〜1.05（ほぼ全戻し or 超え）
#           Cの終点がA付近に収束
#     色: 紫
#
#   [Triangle修正] A-B-C-D-E
#     特徴: 5転換点が必要
#           各波の値幅が連続して縮小（収束）
#           高値・安値の線形傾きが逆符号
#     色: 緑
#
#   [Combination修正] X-Y-Z
#     特徴: Zigzag/Flatが2回以上連続して出現
#           接続波Xが2つの修正構造を繋ぐ
#     色: グレー
#
#   [Impulse推進波] 1-2-3-4-5
#     特徴: 上昇/下降の強い方向性
#           Rule1-3検証済み
#     色: 赤（上昇）/ 青（下降）
# ================================================================

detect_wave_structure <- function(zigzag_df, direction = "bull") {
  if (is.null(zigzag_df) || nrow(zigzag_df) < 3) {
    return(NULL)
  }

  n <- nrow(zigzag_df)
  results <- list()

  # --- Triangle判定（5転換点が必要）---
  if (n >= 5) {
    for (s in 1:(n - 4)) {
      seg <- zigzag_df[s:(s + 4), ]
      prices <- seg$Price
      diffs <- abs(diff(prices))

      # 各波の値幅が縮小しているか（収束チェック）
      is_converging <- all(diff(diffs) < 0)

      # 高値・安値の線形傾き符号チェック
      highs <- prices[seg$Type == "TOP"]
      lows <- prices[seg$Type == "BOTTOM"]
      slope_hi <- if (length(highs) >= 2) diff(range(highs)) else NA
      slope_lo <- if (length(lows) >= 2) diff(range(lows)) else NA

      if (is_converging && !is.na(slope_hi) && !is.na(slope_lo) &&
        sign(slope_hi) != sign(slope_lo)) {
        results <- c(results, list(list(
          type   = "Triangle",
          labels = c("A", "B", "C", "D", "E"),
          pivots = seg,
          color  = "green",
          score  = 3
        )))
        next
      }
    }
  }

  # --- 3転換点での Zigzag / Flat / Combination 判定 ---
  prev_type <- NULL # 直前の修正波タイプ（Combination検出用）

  for (s in 1:(n - 2)) {
    seg <- zigzag_df[s:(s + 2), ]
    prices <- seg$Price
    p1 <- prices[1]
    p2 <- prices[2]
    p3 <- prices[3]

    len_ab <- abs(p2 - p1)
    len_bc <- abs(p3 - p2)
    b_retrace <- if (len_ab > 0) len_ab / abs(p1) else NA # 再定義
    retrace <- if (len_ab > 0) len_bc / len_ab else NA

    # 同方向チェック（推進波除外）
    is_corrective_dir <- (p3 > p1 && p3 < p2) || # 下落修正
      (p3 < p1 && p3 > p2) # 上昇修正（絶対ではない）

    # Bの実際の戻し率
    b_actual_retrace <- if (len_ab > 0) abs(p2 - p1) / abs(p1 - p3) else NA

    # [Combination]: 直前も修正波だった場合
    if (!is.null(prev_type) && prev_type %in% c("Zigzag", "Flat")) {
      results <- c(results, list(list(
        type   = "Combination",
        labels = c("X", "Y", "Z"),
        pivots = seg,
        color  = "#888888",
        score  = 1
      )))
      prev_type <- "Combination"
      next
    }

    # [Flat]: Bがほぼ全戻し(90%〜105%)
    if (!is.na(retrace) && retrace >= 0.85 && retrace <= 1.15) {
      results <- c(results, list(list(
        type        = "Flat",
        labels      = c("A", "B", "C"),
        pivots      = seg,
        color       = "#9B59B6",
        b_retrace   = round(retrace, 3),
        score       = 2
      )))
      prev_type <- "Flat"
      next
    }

    # [Zigzag]: Bが浅い戻り(< 61.8%)
    if (!is.na(retrace) && retrace < 0.618) {
      results <- c(results, list(list(
        type        = "Zigzag",
        labels      = c("A", "B", "C"),
        pivots      = seg,
        color       = "#E67E22",
        b_retrace   = round(retrace, 3),
        score       = 2
      )))
      prev_type <- "Zigzag"
      next
    }

    prev_type <- NULL
  }

  # --- 推進波 (5転換点) ---
  if (n >= 5) {
    for (s in 1:(n - 4)) {
      seg <- zigzag_df[s:(s + 4), ]
      types <- seg$Type
      prices <- seg$Price

      is_bull_imp <- (types[1] == "BOTTOM" && types[2] == "TOP" &&
        types[3] == "BOTTOM" && types[4] == "TOP" &&
        types[5] == "BOTTOM")
      is_bear_imp <- (types[1] == "TOP" && types[2] == "BOTTOM" &&
        types[3] == "TOP" && types[4] == "BOTTOM" &&
        types[5] == "TOP")

      if (!((direction == "bull" && is_bull_imp) ||
        (direction == "bear" && is_bear_imp))) {
        next
      }

      w1 <- abs(prices[2] - prices[1])
      w2 <- abs(prices[3] - prices[2])
      w3 <- abs(prices[4] - prices[3])
      w4 <- abs(prices[5] - prices[4])

      rule1 <- if (direction == "bull") prices[3] > prices[1] else prices[3] < prices[1]
      rule2 <- w3 >= w1
      rule3 <- if (direction == "bull") prices[5] > prices[2] else prices[5] < prices[2]

      w2_ret <- if (w1 > 0) round(w2 / w1, 3) else NA
      w3_ext <- if (w1 > 0) round(w3 / w1, 3) else NA
      w4_ret <- if (w3 > 0) round(w4 / w3, 3) else NA

      all_rules <- rule1 && rule2 && rule3
      score <- sum(c(
        rule1, rule2, rule3,
        !is.na(w2_ret) && w2_ret >= 0.30 && w2_ret <= 0.786,
        !is.na(w3_ext) && w3_ext >= 1.0,
        !is.na(w4_ret) && w4_ret >= 0.20 && w4_ret <= 0.618
      ))

      results <- c(results, list(list(
        type = ifelse(direction == "bull", "Impulse_Bull", "Impulse_Bear"),
        labels = c("1", "2", "3", "4", "5"),
        pivots = seg,
        color = ifelse(direction == "bull", "#E74C3C", "#2980B9"),
        rule1 = rule1, rule2 = rule2, rule3 = rule3,
        all_rules = all_rules,
        w2_retrace = w2_ret,
        w3_extend = w3_ext,
        w4_retrace = w4_ret,
        score = score
      )))
    }
  }

  # スコア降順でソート（信頼性の高いものを先頭に）
  if (length(results) > 0) {
    scores <- sapply(results, function(x) x$score)
    results <- results[order(scores, decreasing = TRUE)]
  }

  types_found <- sapply(results, function(x) x$type)
  message(
    "  [波動構造] 検出: ",
    paste(table(types_found), names(table(types_found)),
      sep = "×", collapse = " / "
    )
  )

  return(results)
}


# ================================================================
# ラベル付与関数（wave_structureリストに Wave 列を追加）
# ================================================================

label_wave_points <- function(wave_structures) {
  if (is.null(wave_structures) || length(wave_structures) == 0) {
    return(NULL)
  }

  labeled <- lapply(wave_structures, function(w) {
    piv <- w$pivots
    piv$Wave <- head(w$labels, nrow(piv))
    piv$WType <- w$type
    piv$Color <- w$color
    piv
  })
  return(labeled)
}


# ================================================================
# PHASE 3: フラクタル波動統合
# ================================================================
#
# ■ フラクタル構造（エリオット波動の核心）
#   上位波動（例：週足Wave3）の中に
#   下位波動（例：日足1-2-3-4-5）が含まれる入れ子構造。
# ================================================================

detect_fractal_waves <- function(df_lower,
                                 df_upper,
                                 threshold_lower = 0.02,
                                 threshold_upper = 0.05,
                                 direction = "bull") {
  message("[Phase3] フラクタル解析開始...")

  zz_lower <- detect_zigzag(df_lower, threshold = threshold_lower)
  zz_upper <- detect_zigzag(df_upper, threshold = threshold_upper)

  ws_lower <- if (!is.null(zz_lower)) detect_wave_structure(zz_lower, direction) else NULL
  ws_upper <- if (!is.null(zz_upper)) detect_wave_structure(zz_upper, direction) else NULL

  # 上位波動の区間に含まれる下位波動を対応付け
  fractal_map <- list()

  if (!is.null(ws_upper)) {
    for (i in seq_along(ws_upper)) {
      parent <- ws_upper[[i]]
      t_start <- min(parent$pivots$DateTime)
      t_end <- max(parent$pivots$DateTime)
      children <- list()

      if (!is.null(ws_lower)) {
        for (j in seq_along(ws_lower)) {
          child <- ws_lower[[j]]
          cs <- min(child$pivots$DateTime)
          ce <- max(child$pivots$DateTime)
          if (cs >= t_start && ce <= t_end) children <- c(children, list(child))
        }
      }

      fractal_map <- c(fractal_map, list(list(
        parent = parent,
        children = children,
        n_children = length(children),
        label = paste0(
          "上位W", i, "(", parent$type, ") → ",
          length(children), "個の下位波動"
        )
      )))
    }
  }

  message(
    "  [フラクタル] 上位: ", length(ws_upper),
    " 件 / 下位: ", length(ws_lower), " 件"
  )

  return(list(
    zigzag_lower = zz_lower,
    zigzag_upper = zz_upper,
    structures_lower = ws_lower,
    structures_upper = ws_upper,
    fractal_map = fractal_map
  ))
}


# ================================================================
# フィボナッチ計算
# ================================================================

calc_fibonacci_levels <- function(high, low) {
  diff_p <- high - low
  retrace <- c(0, 0.236, 0.382, 0.500, 0.618, 0.786, 1.000)
  extend <- c(1.000, 1.272, 1.618, 2.000, 2.618)

  ret_df <- data.frame(
    レベル = paste0(retrace * 100, "%"),
    価格 = round(high - diff_p * retrace, 2),
    種別 = "リトレース",
    stringsAsFactors = FALSE
  )
  ext_df <- data.frame(
    レベル = paste0(extend * 100, "%"),
    価格 = round(low + diff_p * extend, 2),
    種別 = "エクステンション",
    stringsAsFactors = FALSE
  )
  list(retracement = ret_df, extension = ext_df)
}


# ================================================================
# PLOTLY 描画（片対数スケール＋全波動タイプ）
# ================================================================

plot_elliott_full <- function(df,
                              zigzag_df = NULL,
                              wave_structures = NULL,
                              fractal_res = NULL,
                              color_incr = "black",
                              color_decr = "black",
                              show_zigzag = TRUE,
                              show_count = TRUE,
                              show_fractal = TRUE,
                              show_fib_lines = FALSE,
                              fib_start_idx = 0,
                              fib_end_idx = 0,
                              wave_types_filter = c(
                                "Impulse_Bull", "Impulse_Bear",
                                "Zigzag", "Flat",
                                "Triangle", "Combination"
                              ),
                              title_text = "エリオット波動解析（片対数スケール）",
                              chart_type = "candlestick") {
  df_plot <- df[!is.na(df$終値) & df$終値 > 0 &
    !is.na(df$高値) & df$高値 > 0 &
    !is.na(df$安値) & df$安値 > 0 &
    !is.na(df$始値) & df$始値 > 0, ]

  color_map <- c("黒" = "black", "赤" = "red", "緑" = "green", "青" = "blue", "白" = "white")
  ci <- ifelse(color_incr %in% names(color_map), color_map[color_incr], color_incr)
  cd <- ifelse(color_decr %in% names(color_map), color_map[color_decr], color_decr)

  # ---- 初期表示の設定（全体表示＋自動スクロール可） ----
  n_plot <- nrow(df_plot)

  # y軸の範囲を全体の高値・安値に合わせて計算（対数軸の場合はlog10の値を指定する）
  y_min_val <- min(df_plot$安値, na.rm = TRUE)
  y_max_val <- max(df_plot$高値, na.rm = TRUE)
  log_min <- log10(y_min_val)
  log_max <- log10(y_max_val)
  log_diff <- log_max - log_min

  # 画面下部に修正波テキスト用スペース(約18%)を確保
  log_min_expanded <- log_min - log_diff * 0.18
  log_max_expanded <- log_max + log_diff * 0.05

  # ---- ローソク足等（片対数スケール）----
  p <- plot_ly(df_plot,
    x = ~DateTime, type = chart_type,
    open = df_plot$始値, high = df_plot$高値, low = df_plot$安値, close = df_plot$終値,
    increasing = list(line = list(color = ci, width = 1.6), fillcolor = ci),
    decreasing = list(line = list(color = cd, width = 1.6), fillcolor = cd),
    name = "ローソク足"
  )
  p <- p %>%
    layout(
      title = list(text = title_text, font = list(size = 14)),
      dragmode = "pan", # 標準操作をパン(移動)に設定。ズームはマウスホイールで行う。
      xaxis = list(
        title = "",
        rangeslider = list(visible = FALSE),
        type = "category",
        nticks = 10
      ), # categoryで日時の欠損ギャップを詰め、全体表示
      yaxis = list(
        title      = "価格（対数スケール）",
        type       = "log", # ← 片対数スケール（エリオット理論必須）
        tickformat = ",.0f",
        range      = c(log_min_expanded, log_max_expanded)
      ),
      margin = list(t = 50, b = 80), # b=80を追加して凡例との重なりを防ぐ
      legend = list(orientation = "h", y = -0.1), # y=1.06から下部へ移動しModeBarとの被りを回避
      plot_bgcolor = "#fafafa",
      paper_bgcolor = "#fafafa",
      hovermode = "closest",
      hoverdistance = 50
    ) %>%
    event_register(p = ., event = "plotly_click") %>%
    config(
      displayModeBar = TRUE,
      scrollZoom = TRUE, # スクロールズームを常に有効化
      modeBarButtonsToAdd = list("drawline", "drawopenpath", "drawrect", "eraseshape"),
      toImageButtonOptions = list(format = "png", width = 1920, height = 1080, scale = 2)
    )

  # ---- Phase1: ZigZag ----
  if (show_zigzag && !is.null(zigzag_df) && nrow(zigzag_df) > 1) {
    p <- p %>%
      add_lines(
        x = zigzag_df$DateTime, y = zigzag_df$Price,
        line = list(color = "#27AE60", width = 0.5, dash = "solid"), # 1分足は細く
        hoverinfo = "none",
        name = "1分足 (下位枠)",
        inherit = FALSE
      ) %>%
      add_markers(
        x = zigzag_df$DateTime[zigzag_df$Type == "TOP"],
        y = zigzag_df$Price[zigzag_df$Type == "TOP"],
        marker = list(
          symbol = "triangle-down", size = 8,
          color = "#E74C3C",
          line = list(color = "white", width = 1)
        ),
        text = paste0("<b>[高値転換 Pivot]</b><br>日時: ", format(zigzag_df$DateTime[zigzag_df$Type == "TOP"], "%Y-%m-%d %H:%M"), "<br>価格: <b>", round(zigzag_df$Price[zigzag_df$Type == "TOP"], 2), "</b>"),
        hoverinfo = "text",
        showlegend = FALSE,
        name = "高値転換",
        inherit = FALSE
      ) %>%
      add_markers(
        x = zigzag_df$DateTime[zigzag_df$Type == "BOTTOM"],
        y = zigzag_df$Price[zigzag_df$Type == "BOTTOM"],
        marker = list(
          symbol = "triangle-up", size = 8,
          color = "#27AE60",
          line = list(color = "white", width = 1)
        ),
        text = paste0("<b>[安値転換 Pivot]</b><br>日時: ", format(zigzag_df$DateTime[zigzag_df$Type == "BOTTOM"], "%Y-%m-%d %H:%M"), "<br>価格: <b>", round(zigzag_df$Price[zigzag_df$Type == "BOTTOM"], 2), "</b>"),
        hoverinfo = "text",
        showlegend = FALSE,
        name = "安値転換",
        inherit = FALSE
      )
  }

  # ---- Phase2+: 波動ラベル（全タイプ色分け廃止・ブラケット追加）----
  bracket_shapes <- list()
  if (show_count && !is.null(wave_structures)) {
    # 凡例は「1分足 (下位枠)」に統一されているため波動タイプごとのlegendは作成しない
    wave_idx_corr <- 0
    for (w in wave_structures) {
      if (!any(grepl(gsub("_Bull|_Bear", "", w$type), wave_types_filter))) next

      piv <- w$pivots
      lbls <- head(w$labels, nrow(piv))
      # 波はすべて下位足基準色（緑）で単線（solid）
      col <- "#27AE60"
      line_dash <- "solid"

      # 修正波タイプの記号マッピング（ユーザー提案に基づく省スペース表示）
      ja_type <- switch(w$type,
        "Zigzag" = "J",
        "Flat" = "F",
        "Triangle" = "T",
        "Combination" = "C",
        ""
      )

      # 波形の描画（凡例は出さない）
      p <- p %>% add_lines(
        x = piv$DateTime, y = piv$Price,
        line = list(color = col, width = 0.8, dash = line_dash),
        name = "エリオット波動", showlegend = FALSE, inherit = FALSE
      )

      # 修正波の場合は下部ブラケットを描画する
      if (ja_type != "") {
        t_start <- min(piv$DateTime)
        t_end <- max(piv$DateTime)

        is_combination <- w$type == "Combination"

        if (is_combination) {
          # Combinationは一番下（第0階層）に配置
          y_line_top <- 0.04
          y_line_bottom <- -0.01
          y_text <- -0.03
        } else {
          # その他の修正波（Zigzag, Flat, Triangle）は順番に4段に散らして重なりを防ぐ
          wave_idx_corr <- wave_idx_corr + 1
          tier <- (wave_idx_corr %% 4) # 0, 1, 2, 3

          # 第1〜第4階層までY座標をずらす
          y_line_top <- 0.16
          y_line_bottom <- 0.11 - (0.02 * tier)
          y_text <- 0.09 - (0.02 * tier)
        }

        # カテゴリ軸対応のため数値インデックスに変換（JS用に0-indexedへ）
        idx_start <- match(t_start, df_plot$DateTime) - 1
        idx_end <- match(t_end, df_plot$DateTime) - 1
        idx_mid <- match(piv$DateTime[ceiling(nrow(piv) / 2)], df_plot$DateTime) - 1

        # 縦線と横線を引いてブラケットを作成 (add_segmentsはyref="paper"を無視するためshapesリストに蓄積)
        bracket_shapes[[length(bracket_shapes) + 1]] <- list(type = "line", x0 = idx_start, x1 = idx_start, y0 = y_line_top, y1 = y_line_bottom, yref = "paper", line = list(color = "rgba(136, 136, 136, 0.7)", width = 1.0))
        bracket_shapes[[length(bracket_shapes) + 1]] <- list(type = "line", x0 = idx_end, x1 = idx_end, y0 = y_line_top, y1 = y_line_bottom, yref = "paper", line = list(color = "rgba(136, 136, 136, 0.7)", width = 1.0))
        bracket_shapes[[length(bracket_shapes) + 1]] <- list(type = "line", x0 = idx_start, x1 = idx_end, y0 = y_line_bottom, y1 = y_line_bottom, yref = "paper", line = list(color = "rgba(136, 136, 136, 0.7)", width = 1.0))

        p <- p %>%
          add_annotations(
            x = idx_mid, # 中央付近の転換点をインデックスとして指定
            y = y_text,
            yref = "paper",
            text = paste0("<b>", ja_type, "</b>"),
            showarrow = FALSE,
            xanchor = "center",
            yanchor = "top",
            font = list(size = 11, color = if (is_combination) "#333333" else "#666666"),
            bgcolor = "rgba(255, 255, 255, 0.85)", # 重なり対策：背後が薄く透ける白背景（スカシ効果）
            bordercolor = "rgba(200, 200, 200, 0.5)",
            borderwidth = 1,
            borderpad = 2
          )
      }

      # ラベルアノテーション（a, b, c 等）
      for (i in seq_len(nrow(piv))) {
        lbl <- lbls[i]
        y_offset <- if (piv$Type[i] == "TOP") {
          piv$Price[i] * 1.003
        } else {
          piv$Price[i] * 0.997
        }

        # 枠線（bordercolor, borderwidth）を削除してテキストのみを強調表示する
        p <- p %>% add_annotations(
          x = piv$DateTime[i],
          y = log10(y_offset),
          text = paste0("<b>", lbl, "</b>"),
          showarrow = FALSE,
          font = list(size = 14, color = col)
        )
      }
    }
    if (length(bracket_shapes) > 0) {
      p <- p %>% layout(shapes = bracket_shapes)

      # 画面右上に凡例を追加 (FIB起点とかぶらないように右上へ移動)
      p <- p %>% add_annotations(
        x = 0.01, y = 0.99,
        xref = "paper", yref = "paper",
        text = "<b>凡例:</b> J=ジグザグ / F=フラット / T=三角 / C=複合",
        showarrow = FALSE, xanchor = "left", yanchor = "top",
        font = list(size = 10, color = "#555555"),
        bgcolor = "rgba(255, 255, 255, 0.75)", bordercolor = "#CCCCCC", borderwidth = 1, borderpad = 3
      )
    }
  }

  # ---- Phase3: フラクタル（上位足ZigZag）----
  if (show_fractal && !is.null(fractal_res)) {
    zz_up <- fractal_res$zigzag_upper
    if (!is.null(zz_up) && nrow(zz_up) > 1) {
      p <- p %>% add_lines(
        x = zz_up$DateTime, y = zz_up$Price,
        line = list(color = "#FF8C00", width = 1.5, dash = "solid"), # 10分足(上位足)は橙色で中太
        name = "10分足 (上位枠)", inherit = FALSE
      )
    }
  }

  # ---- フィボナッチ水平線 ----
  if (show_fib_lines) {
    high_p <- NULL
    low_p <- NULL
    x_start <- min(df_plot$DateTime)
    fib_x1 <- NULL
    fib_y1 <- NULL
    fib_x2 <- NULL
    fib_y2 <- NULL

    # 手動指定があれば優先し、なければZigZagのPrice幅から自動計算
    if (!is.null(fib_start_idx) && !is.na(fib_start_idx) && fib_start_idx > 0 &&
      !is.null(fib_end_idx) && !is.na(fib_end_idx) && fib_end_idx > 0) {
      if (!is.null(zigzag_df) && nrow(zigzag_df) > 0) {
        row1 <- zigzag_df[zigzag_df$Index == fib_start_idx, ]
        row2 <- zigzag_df[zigzag_df$Index == fib_end_idx, ]

        if (nrow(row1) > 0 && nrow(row2) > 0) {
          fib_y1 <- row1$Price[1]
          fib_y2 <- row2$Price[1]
          fib_x1 <- row1$DateTime[1]
          fib_x2 <- row2$DateTime[1]
          high_p <- max(fib_y1, fib_y2)
          low_p <- min(fib_y1, fib_y2)
          x_start <- min(fib_x1, fib_x2)
        }
      }
    } else if (!is.null(zigzag_df) && nrow(zigzag_df) >= 2) {
      idx_h <- which.max(zigzag_df$Price)[1]
      idx_l <- which.min(zigzag_df$Price)[1]
      high_p <- zigzag_df$Price[idx_h]
      low_p <- zigzag_df$Price[idx_l]

      if (!is.na(idx_h) && !is.na(idx_l)) {
        fib_x1 <- zigzag_df$DateTime[idx_h]
        fib_y1 <- zigzag_df$Price[idx_h]
        fib_x2 <- zigzag_df$DateTime[idx_l]
        fib_y2 <- zigzag_df$Price[idx_l]
        x_start <- min(fib_x1, fib_x2)
      }
    }

    if (!is.null(high_p) && !is.null(low_p)) {
      # ---- 基軸ライン（青破線）と起終点のマーカー描画 ----
      if (!is.null(fib_x1) && !is.null(fib_x2)) {
        p <- p %>%
          add_segments(
            x = x_start, xend = x_start,
            y = fib_y1, yend = fib_y2,
            line = list(color = "#3498DB", width = 2.5, dash = "dashdot"),
            name = "Fib基軸", showlegend = FALSE, inherit = FALSE
          ) %>%
          add_annotations(
            x = x_start, y = log10(fib_y1),
            text = "<b>[Fib起点]</b>", font = list(color = "white", size = 11),
            bgcolor = "#3498DB", borderpad = 3,
            showarrow = TRUE, arrowhead = 2, ax = 0, ay = if (fib_y1 == high_p) -30 else 30
          ) %>%
          add_annotations(
            x = x_start, y = log10(fib_y2),
            text = "<b>[Fib終点]</b>", font = list(color = "white", size = 11),
            bgcolor = "#E74C3C", borderpad = 3,
            showarrow = TRUE, arrowhead = 2, ax = 0, ay = if (fib_y2 == high_p) -30 else 30
          )
      }

      fib <- calc_fibonacci_levels(high_p, low_p)

      for (k in seq_len(nrow(fib$retracement))) {
        fp <- fib$retracement$価格[k]
        lbl <- fib$retracement$レベル[k]
        fc <- "#3498DB" # 水平ラインはすべてブルーに統一
        is_key <- lbl %in% c("38.2%", "50%", "61.8%")

        p <- p %>%
          add_segments(
            x = x_start, xend = max(df_plot$DateTime),
            y = fp, yend = fp,
            line = list(
              color = fc,
              width = ifelse(is_key, 1.8, 1.0),
              dash = ifelse(is_key, "solid", "dot")
            ),
            showlegend = FALSE, inherit = FALSE
          ) %>%
          add_annotations(
            x = x_start, y = log10(fp),
            text = paste0("Fib ", lbl, " "),
            showarrow = FALSE, xanchor = "right",
            font = list(size = 9, color = fc)
          )
      }
    }
  }

  p <- config(p,
    responsive = TRUE,
    displaylogo = FALSE,
    displayModeBar = TRUE,
    editable = TRUE,
    scrollZoom = TRUE,
    toImageButtonOptions = list(
      format = "png",
      width = 1920,
      height = 1080,
      scale = 2
    ),
    # 描画機能を有効化（カスタムツールバーから操作するためUI上は非表示にする）
    modeBarButtonsToAdd = c(
      "drawline",
      "drawopenpath",
      "drawrect",
      "eraseshape"
    ),
    # lasso/selectは不要
    modeBarButtonsToRemove = c("lasso2d", "select2d"),
    edits = list(
      shapePosition = TRUE,
      annotationPosition = TRUE,
      annotationText = TRUE
    )
  )
  return(p)
}


# ================================================================
# 全解析一括実行ラッパー
# ================================================================

run_full_elliott_analysis <- function(df,
                                      threshold = 0.02,
                                      direction = "bull",
                                      df_upper = NULL,
                                      threshold_upper = 0.05) {
  message("\n===== エリオット波動 全解析開始 =====")

  # Phase 1
  message("[Phase1] ZigZag 抽出...")
  zigzag <- detect_zigzag(df, threshold = threshold, use_highlow = TRUE)

  # Phase 2+
  message("[Phase2+] 波動構造分析...")
  wave_structures <- if (!is.null(zigzag) && nrow(zigzag) >= 3) {
    detect_wave_structure(zigzag, direction = direction)
  } else {
    NULL
  }

  # Phase 3
  message("[Phase3] フラクタル統合...")
  fractal_res <- if (!is.null(df_upper)) {
    tryCatch(
      detect_fractal_waves(df, df_upper,
        threshold_lower = threshold,
        threshold_upper = threshold_upper,
        direction       = direction
      ),
      error = function(e) {
        message("  フラクタル解析エラー: ", e$message)
        NULL
      }
    )
  } else {
    NULL
  }

  # フィボナッチ
  fib_high <- max(df$高値, na.rm = TRUE)
  fib_low <- min(df$安値, na.rm = TRUE)
  fib <- calc_fibonacci_levels(fib_high, fib_low)

  # タイプ別集計
  type_counts <- if (!is.null(wave_structures)) {
    table(sapply(wave_structures, function(x) x$type))
  } else {
    table(character(0))
  }

  message("===== 解析完了 =====\n")

  return(list(
    zigzag = zigzag,
    wave_structures = wave_structures,
    fractal_res = fractal_res,
    fibonacci = fib,
    type_counts = type_counts,
    n_impulse = sum(grepl("Impulse", names(type_counts)) *
      type_counts[grepl("Impulse", names(type_counts))]),
    n_corrective = length(wave_structures) -
      sum(grepl("Impulse", names(type_counts)) *
        type_counts[grepl("Impulse", names(type_counts))])
  ))
}
wave_detect <- function(df_part, threshold_val) {
  # 1. server.R の 'time' 列を、エンジンが求める 'DateTime' に変換
  calc_df <- data.frame(
    DateTime = df_part$time,
    終値 = df_part$close,
    高値 = df_part$high,
    安値 = df_part$low
  )

  # 2. 本体の detect_zigzag エンジンを実行
  #    threshold は % 単位で受け取るため 100 で割ります
  res <- detect_zigzag(calc_df, threshold = threshold_val / 100, use_highlow = TRUE)

  # 3. チャート描画用に、データの行数と同じ長さのベクトルを作成
  out <- rep(NA, nrow(df_part))
  if (!is.null(res) && nrow(res) > 0) {
    out[res$Index] <- res$Price
  }
  return(out)
=======
#C:/Users/user/Desktop/test7/debugTool7/R/wave_detect.R


detect_zigzag <- function(df, threshold=0.01) { 
  n <- nrow(df)
  points <- data.frame(Index=1, Price=df$終値[1])
  last_dir <- 0
  for(i in 2:n){
    change <- (df$終値[i]-tail(points$Price,1))/tail(points$Price,1)
    if(abs(change)>=threshold){
      dir <- sign(change)
      if(dir!=last_dir){
        points <- rbind(points,data.frame(Index=i,Price=df$終値[i]))
        last_dir <- dir
      }
    }
  }
  points$DateTime <- df$DateTime[points$Index]
  return(points)
>>>>>>> old-history/main
}
