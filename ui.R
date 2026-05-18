#C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/ui.R
library(shiny)
library(shinydashboard)
library(plotly)
library(shinyjs)

if (!exists("DATA_DIR")) DATA_DIR <- "C:/Users/user/Desktop/test8/debugTool8/data_cache"
data_files <- list.files(DATA_DIR, pattern = "\\.rds$")

ui <- dashboardPage(
  dashboardHeader(disable = TRUE),
  dashboardSidebar(disable = TRUE),
  dashboardBody(
    useShinyjs(),
    tags$head(
      tags$style(HTML("
        .content-wrapper { margin-left: 0 !important; padding: 15px !important; background: #eaedf2 !important; }
        .control-box { background: #fff; border-radius: 4px; padding: 10px; margin-bottom: 10px; box-shadow: 0 2px 4px rgba(0,0,0,0.05); border: 1px solid #d2d6de; min-height: 385px; }
        .zone-title { font-weight: bold; margin-bottom: 12px; padding-bottom: 8px; border-bottom: 1px solid #eee; font-size: 13px; color: #333; }
        .btn-tool { width: 100%; text-align: left; margin-bottom: 4px; border: 1px solid #ddd; background: #f9f9f9; padding: 6px 12px; font-size: 13px; }
        .btn-tool.active { background: #007bff !important; color: #fff !important; border-color: #004a99 !important; border-width: 3px !important; font-weight: bold; box-shadow: inset 0 3px 5px rgba(0,0,0,0.3); }
        .btn-undo { background: #f39c12 !important; color: #fff !important; }
        .btn-redo { background: #00a65a !important; color: #fff !important; }
        .btn-reset { background: #00c0ef !important; color: #fff !important; }
        .btn-clear { background: #dd4b39 !important; color: #fff !important; }
        .status-display { background: #f8f9fa; padding: 10px 15px; border: 3px solid #007bff; border-radius: 6px; font-size: 16px; font-weight: bold; color: #0056b3; margin-top: 10px; box-shadow: 0 2px 4px rgba(0,0,0,0.1); }
      ")),
      tags$script(HTML("
        var current_js_tool = 'pan';
        Shiny.addCustomMessageHandler('set_js_tool', function(tool) { current_js_tool = tool; });

        Shiny.addCustomMessageHandler('js_reset_view', function(msg) {
          var el = document.getElementById('main_chart');
          if(el) Plotly.relayout(el, { 'xaxis.range': msg.xr, 'yaxis.range': msg.yr });
        });

        // 日付・座標の安全な取得 (文字列・数値両対応)
        function get_ms(val) {
          if(!val) return 0;
          var d = new Date(val);
          return isNaN(d.getTime()) ? parseFloat(val) : d.getTime();
        }

        // スナップ計算 (しきい値付き：近くに高値・安値がある場合のみ吸着)
        function get_nearest_snap(el, target_x, target_y) {
          if(!el._candleData) return {y: target_y, x: target_x};
          var d = el._candleData;
          var tx = get_ms(target_x);
          var best_idx = 0, min_dx = Infinity;
          for(var i=0; i<d.x.length; i++) {
            var dx = Math.abs(get_ms(d.x[i]) - tx);
            if(dx < min_dx) { min_dx = dx; best_idx = i; }
          }
          
          // Xのしきい値判定 (バー2本分程度の距離)
          var xr = el.layout.xaxis.range;
          var x_range = Math.abs(get_ms(xr[1]) - get_ms(xr[0]));
          if(min_dx > x_range * 0.02) return {y: target_y, x: target_x};

          var prices = [d.high[best_idx], d.low[best_idx], d.open[best_idx], d.close[best_idx]].filter(Boolean);
          var nearest_y = prices[0], min_dist = Infinity;
          var log_ty = Math.log10(target_y);
          for(var i=0; i<prices.length; i++){
            var dist = Math.abs(Math.log10(prices[i]) - log_ty);
            if(dist < min_dist) { min_dist = dist; nearest_y = prices[i]; }
          }
          
          // Yのしきい値判定 (チャート縦幅の3%程度)
          var y_range_log = Math.abs(el.layout.yaxis.range[1] - el.layout.yaxis.range[0]);
          if(min_dist > y_range_log * 0.03) return {y: target_y, x: target_x};

          return {y: nearest_y, x: d.x[best_idx]};
        }

        Shiny.addCustomMessageHandler('js_add_triangle', function(msg) {
          var el = document.getElementById('main_chart'); if(!el) return;
          Plotly.relayout(el, { dragmode: 'pan' });
          
          var xr = el.layout.xaxis.range, yr = el.layout.yaxis.range;
          var t0 = get_ms(xr[0]), t1 = get_ms(xr[1]);
          var cx = (t0 + t1) / 2;
          var cy_log = (parseFloat(yr[0]) + parseFloat(yr[1])) / 2;
          var tw = (t1 - t0) * 0.15; 
          var yh_log = (parseFloat(yr[1]) - parseFloat(yr[0])) * 0.2; 
          var y_top = Math.pow(10, cy_log + yh_log), y_btm = Math.pow(10, cy_log - yh_log);
          
          var new_tri = {
            type: 'path', is_tri: true, cx: cx, cy_log: cy_log, current_s: 1.0,
            path: 'M ' + (cx - tw) + ',' + y_btm + ' L ' + (cx + tw) + ',' + y_btm + ' L ' + cx + ',' + y_top + ' Z',
            line: { color: msg.color, width: msg.width }, fillcolor: 'rgba(0,0,0,0.1)',
            editable: true, captureevents: true
          };
          var updated = (el.layout.shapes || []).concat(new_tri);
          Plotly.relayout(el, {shapes: updated});
          Shiny.setInputValue('sync_shapes_json', JSON.stringify(updated));
        });

          function apply_interaction_logic(el) {
            if(el._logic_applied) return; el._logic_applied = true;
            console.log('[JS実況] チャートのインタラクションを開始');
            
            // スナップ用のデータを保持
            el._candleData = el.data[0];

            // 1. 文字入力 (成功コードの同期ロジックを移植)
            window.addEventListener('mousedown', function(evt) {
              if(current_js_tool !== 'text') return;
              var rect = el.getBoundingClientRect();
              if(evt.clientX >= rect.left && evt.clientX <= rect.right && evt.clientY >= rect.top && evt.clientY <= rect.bottom) {
                if (evt.clientY - rect.top < el._fullLayout.margin.t) return;
                evt.stopImmediatePropagation(); evt.preventDefault();
                
                var xVal = el._fullLayout.xaxis.p2c(evt.clientX - rect.left - el._fullLayout.margin.l);
                var yVal = Math.pow(10, el._fullLayout.yaxis.p2c(evt.clientY - rect.top - el._fullLayout.margin.t));
                
                var oldInput = document.getElementById('floating_text_input');
                if(oldInput) oldInput.parentElement.removeChild(oldInput);
                
                var input = document.createElement('input');
                input.id = 'floating_text_input';
                input.type = 'text';
                input.style.position = 'fixed';
                input.style.left = evt.clientX + 'px';
                input.style.top = evt.clientY + 'px';
                input.style.zIndex = 10000;
                input.style.padding = '2px 4px';
                input.style.border = '2px solid #007bff';
                input.placeholder = '文字...';
                
                document.body.appendChild(input);
                input.focus();
                
                var commitText = function() {
                  var text = input.value;
                  if(text && input.parentElement) {
                    var annos = JSON.parse(JSON.stringify(el.layout.annotations || []));
                    annos.push({
                      x: xVal, y: yVal, text: text,
                      showarrow: false, xref: 'x', yref: 'y',
                      font: { color: document.getElementById('style_color').value, size: 14 },
                      captureevents: true, editable: true
                    });
                    // 即時反映とRへの強制同期 (priority: event)
                    Plotly.relayout(el, { annotations: annos });
                    Shiny.setInputValue('sync_annotations_json', JSON.stringify(annos), {priority: 'event'});
                  }
                  if(input.parentElement) input.parentElement.removeChild(input);
                };
                
                input.addEventListener('keydown', function(e) {
                  if(e.key === 'Enter') commitText();
                  if(e.key === 'Escape') if(input.parentElement) input.parentElement.removeChild(input);
                });
                input.addEventListener('blur', function() { setTimeout(function(){ if(input.parentElement) commitText(); }, 150); });
              }
            }, true);


            // 2. 三角形の拡大縮小 (感度向上版)
            el.on('plotly_hover', function(data) {
              if(current_js_tool !== 'tri') return;
              window._hovered_tri = data.points[0];
            });

            el.addEventListener('wheel', function(evt) {
              if(current_js_tool !== 'tri') return;
              var shapes = JSON.parse(JSON.stringify(el.layout.shapes || []));
              var needs_update = false;
              
              shapes.forEach(function(sh) {
                if(sh.is_tri) {
                  evt.preventDefault();
                  var scale = (evt.deltaY > 0) ? 0.90 : 1.10; // 感度を調整
                  sh.current_s *= scale;
                  
                  // 現在のパスから頂点の座標を取得し、中心からの相対距離でスケーリング
                  var xr = el.layout.xaxis.range, yr = el.layout.yaxis.range;
                  var t0 = get_ms(xr[0]), t1 = get_ms(xr[1]);
                  var tw = (t1 - t0) * 0.15 * sh.current_s;
                  var yh_log = (parseFloat(yr[1]) - parseFloat(yr[0])) * 0.2 * sh.current_s;
                  
                  // ドラッグ移動後の座標(sh.cx, sh.cy_log)を維持しつつ、サイズのみ変更
                  var y_top = Math.pow(10, sh.cy_log + yh_log);
                  var y_btm = Math.pow(10, sh.cy_log - yh_log);
                  
                  sh.path = 'M ' + (sh.cx - tw) + ',' + y_btm + ' L ' + (sh.cx + tw) + ',' + y_btm + ' L ' + sh.cx + ',' + y_top + ' Z';
                  needs_update = true;
                }
              });
              
              if(needs_update) {
                Plotly.relayout(el, {shapes: shapes});
                Shiny.setInputValue('sync_shapes_json', JSON.stringify(shapes), {priority: 'event'});
              }
            }, {passive: false});

          // 3. 移動・スナップ・同期の統合管理 (ジャンプ防止・条件付きスナップ版)
          el.on('plotly_relayout', function(event) {
            if(event.is_snap) return;
            var shapes = JSON.parse(JSON.stringify(el.layout.shapes || []));
            var annos = JSON.parse(JSON.stringify(el.layout.annotations || []));
            var needs_update = false;

            // スナップ用データの再確保
            if(!el._candleData && el.data && el.data[0]) el._candleData = el.data[0];

            for(var key in event) {
              if(key.indexOf('shapes') !== -1) {
                var idx = (key.indexOf('[') !== -1) ? parseInt(key.split('[')[1]) : shapes.length - 1;
                var sh = shapes[idx]; if(!sh) continue;
                
                sh.editable = true; sh.captureevents = true;

                // --- 三角形の移動座標同期 ---
                if(sh.is_tri && sh.path) {
                  var p = sh.path.replace(/[MLZ]/g, '').trim().split(/[ ,]+/);
                  if(p.length >= 6) {
                    var x_btm_l = parseFloat(p[0]), y_btm = parseFloat(p[1]);
                    var x_btm_r = parseFloat(p[2]);
                    var x_top = parseFloat(p[4]), y_top = parseFloat(p[5]);
                    sh.cx = x_top;
                    sh.cy_log = (Math.log10(y_top) + Math.log10(y_btm)) / 2;
                  }
                }

                // --- 賢いオートスナップ (近くに節目がある場合のみ発動) ---
                if(sh.type === 'line') {
                  var s0 = get_nearest_snap(el, sh.x0, sh.y0);
                  var s1 = get_nearest_snap(el, sh.x1, sh.y1);

                  // 2点間の価格差が極小なら水平線、x座標が同じなら垂直線
                  var is_h = Math.abs(sh.y0 - sh.y1) < 0.0001 || current_js_tool === 'hline';
                  var is_v = sh.x0 === sh.x1 || current_js_tool === 'vline';

                  if(is_h) {
                    sh.y0 = sh.y1 = s0.y;
                  } else if(is_v) {
                    sh.x0 = sh.x1 = s0.x;
                  } else {
                    sh.x0 = s0.x; sh.y0 = s0.y; sh.x1 = s1.x; sh.y1 = s1.y;
                  }
                  needs_update = true;
                } else if(sh.type === 'rect' || sh.type === 'circle') {
                  var s0 = get_nearest_snap(el, sh.x0, sh.y0);
                  var s1 = get_nearest_snap(el, sh.x1, sh.y1);
                  sh.x0 = s0.x; sh.y0 = s0.y; sh.x1 = s1.x; sh.y1 = s1.y;
                  needs_update = true;
                }

                // 平行線の2本目生成
                if(current_js_tool === 'channel' && !sh._channeled) {
                  var yRange = el.layout.yaxis.range;
                  var offset = (parseFloat(yRange[1]) - parseFloat(yRange[0])) * 0.08;
                  var child = JSON.parse(JSON.stringify(sh));
                  child.y0 = Math.pow(10, Math.log10(sh.y0) - offset);
                  child.y1 = Math.pow(10, Math.log10(sh.y1) - offset);
                  child._channeled = true; sh._channeled = true;
                  shapes.push(child);
                  needs_update = true;
                }
              }
            }

            if(needs_update) {
              // Plotly.react ではなく relayout を使用し、座標のジャンプを防ぐ
              Plotly.relayout(el, { shapes: shapes, is_snap: true });
            }

            // Rサーバーへの同期 (スナップ完了後に送信)
            clearTimeout(window._syncTimer);
            window._syncTimer = setTimeout(function() {
              var s_json = JSON.stringify(shapes), a_json = JSON.stringify(annos);
              if (window._lastS === s_json && window._lastA === a_json) return;
              window._lastS = s_json; window._lastA = a_json;
              Shiny.setInputValue('sync_shapes_json', s_json);
              Shiny.setInputValue('sync_annotations_json', a_json);
            }, 300);
          });
          }
      "))
    ),
    div(style="font-size:12px; color:#888;", "System Version: 3.0.5 (Live Tracing)"),
    actionButton("close_full", "全画面を閉じる", class = "btn btn-danger btn-xs"),
    br(), br(),
    fluidRow(
      column(3, div(class = "control-box", div(class = "zone-title", "1. 描画ツール"),
        actionButton("tool_pan", "✥ 移動 (Pan)", class = "btn-tool"),
        actionButton("tool_line", "✎ トレンド線", class = "btn-tool"),
        actionButton("tool_hline", "━ 水平線", class = "btn-tool"),
        actionButton("tool_vline", "┃ 垂直線", class = "btn-tool"),
        actionButton("tool_rect", "▭ 矩形 (□)", class = "btn-tool"),
        actionButton("tool_circle", "○ 円 (○)", class = "btn-tool"),
        actionButton("tool_tri", "▲ 三角形 (△)", class = "btn-tool"),
        actionButton("tool_text", "A 文字配置 (T)", class = "btn-tool"),
        actionButton("tool_channel", "≡ 平行線 (Channel)", class = "btn-tool")
      )),
      column(2, div(class = "control-box", div(class = "zone-title", "2. スタイル"),
        selectInput("style_color", NULL, choices = c("黒"="black", "赤"="red", "青"="blue", "緑"="green")),
        selectInput("style_width", NULL, choices = c("細(1)"=1, "中(2)"=2, "太(3)"=3))
      )),
      column(3, div(class = "control-box", div(class = "zone-title", "3. 修正・文字"),
        fluidRow(column(6, actionButton("btn_undo", "戻す", class = "btn-undo", style="width:100%")),
                 column(6, actionButton("btn_redo", "進む", class = "btn-redo", style="width:100%"))),
        br(),
        fluidRow(column(6, actionButton("btn_reset_view", "表示リセット", class = "btn-reset", style="width:100%")),
                 column(6, actionButton("btn_clear", "全消去", class = "btn-clear", style="width:100%")))
      )),
      column(4, div(class = "control-box", div(class = "zone-title", "チャート設定"),
        fluidRow(column(6, selectInput("select_high", "上位:", choices=data_files, selected="30min.rds")),
                 column(6, selectInput("select_low", "下位:", choices=data_files, selected="1min.rds"))),
        radioButtons("tf_active", NULL, choices=c("上位"="high", "下位"="low"), inline=TRUE),
        hr(),
        checkboxInput("opt_wave", "自動波動カウント", value = TRUE),
        checkboxInput("opt_fractal", "フラクタル表示", value = FALSE),
        div(class = "status-display", uiOutput("status_msg"))
      ))
    ),
    fluidRow(column(12, plotlyOutput("main_chart", height = "600px")))
  )
)
