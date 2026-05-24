# C:/Users/user/Desktop/test8/debugTool8/ElliottWave_Pro_System/EW_Pro_UI.R
library(shiny)
library(shinydashboard)
library(plotly)
library(shinyjs)

ui <- dashboardPage(
  dashboardHeader(title = "ElliottWave Pro", titleWidth = 230),
  dashboardSidebar(
    width = 230,
    sidebarMenu(
      menuItem("メインチャート", tabName = "chart", icon = icon("line-chart"))
    )
  ),
  dashboardBody(
    useShinyjs(),
    tags$head(
      tags$style(HTML("
        .main-svg { background-color: transparent !important; }
        .modebar { display: none !important; }
        .box-title { font-weight: bold; }
        .version-label { color: #d9534f; font-weight: bold; margin-bottom: 5px; font-size: 15px; }
        #floating_text_input { 
          box-shadow: 0 4px 15px rgba(0,0,0,0.3); 
          z-index: 30000 !important; 
          border: 2px solid #d9534f;
          border-radius: 4px;
          padding: 8px 12px;
          outline: none;
          background: white;
          position: fixed;
        }
        .status-box {
          border-left: 5px solid #007bff;
          padding: 12px;
          background-color: #f8f9fa;
          margin-top: 10px;
          font-weight: bold;
          font-size: 14px;
        }
        .btn-drawing { text-align: left; margin-bottom: 5px; width: 100%; font-size: 13px; }
      ")),
      tags$script(HTML("
        var current_js_tool = 'pan';
        Shiny.addCustomMessageHandler('set_js_tool', function(msg) {
          current_js_tool = msg;
        });

        function get_ms(val) {
          if(!val) return 0;
          var d = new Date(val);
          return isNaN(d.getTime()) ? parseFloat(val) : d.getTime();
        }

        $(document).on('shiny:connected', function() {
          var el = document.getElementById('main_chart');
          if(!el) return;

          // --- 1. 文字入力 (zIndex: 30000 / 最前面) ---
          window.addEventListener('mousedown', function(evt) {
            if(current_js_tool !== 'text') return;
            var rect = el.getBoundingClientRect();
            if(evt.clientX >= rect.left && evt.clientX <= rect.right && evt.clientY >= rect.top && evt.clientY <= rect.bottom) {
              if (!el._fullLayout) return;
              var margin = el._fullLayout.margin;
              if (evt.clientX - rect.left < margin.l || evt.clientY - rect.top < margin.t) return;
              
              evt.stopImmediatePropagation(); evt.preventDefault();
              
              var xVal = el._fullLayout.xaxis.p2c(evt.clientX - rect.left - margin.l);
              var yVal = Math.pow(10, el._fullLayout.yaxis.p2c(evt.clientY - rect.top - margin.t));
              
              var oldInput = document.getElementById('floating_text_input');
              if(oldInput) oldInput.parentElement.removeChild(oldInput);
              
              var input = document.createElement('input');
              input.id = 'floating_text_input';
              input.type = 'text';
              input.style.left = evt.clientX + 'px';
              input.style.top = evt.clientY + 'px';
              input.placeholder = '文字を入力してEnter...';
              
              document.body.appendChild(input);
              setTimeout(function(){ input.focus(); }, 50);
              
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
                  Plotly.relayout(el, { annotations: annos });
                  Shiny.setInputValue('sync_annotations_json', JSON.stringify(annos), {priority: 'event'});
                }
                if(input.parentElement) input.parentElement.removeChild(input);
              };
              
              input.addEventListener('keydown', function(e) {
                if(e.key === 'Enter') commitText();
                if(e.key === 'Escape') if(input.parentElement) input.parentElement.removeChild(input);
              });
            }
          }, true);

          // --- 2. 三角形の 10% 安定伸縮 ---
          el.addEventListener('wheel', function(evt) {
            if(current_js_tool !== 'tri') return;
            var shapes = JSON.parse(JSON.stringify(el.layout.shapes || []));
            var needs_update = false;
            
            shapes.forEach(function(sh) {
              if(sh.is_tri) {
                evt.preventDefault();
                evt.stopPropagation();
                var scale = (evt.deltaY > 0) ? 0.90 : 1.10;
                sh.current_s = (sh.current_s || 1.0) * scale;
                
                var xr = el.layout.xaxis.range, yr = el.layout.yaxis.range;
                var tw = (get_ms(xr[1]) - get_ms(xr[0])) * 0.15 * sh.current_s;
                var yh_log = (parseFloat(yr[1]) - parseFloat(yr[0])) * 0.2 * sh.current_s;
                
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
          
          // --- 【重要】作図の瞬間を逃さない高感度同期センサー ---
          el.on('plotly_relayout', function(data) {
             console.log('📢 [JS実況] チャートの変更を感知。Rサーバーへ同期パルスを送信中...');
             Shiny.setInputValue('sync_shapes_json', JSON.stringify(el.layout.shapes || []), {priority: 'event'});
             Shiny.setInputValue('sync_annotations_json', JSON.stringify(el.layout.annotations || []), {priority: 'event'});
          });
        });

        Shiny.addCustomMessageHandler('js_add_triangle', function(msg) {
          var el = document.getElementById('main_chart'); if(!el) return;
          var xr = el.layout.xaxis.range, yr = el.layout.yaxis.range;
          var cx = (get_ms(xr[0]) + get_ms(xr[1])) / 2;
          var cy_log = (parseFloat(yr[0]) + parseFloat(yr[1])) / 2;
          var tw = (get_ms(xr[1]) - get_ms(xr[0])) * 0.15;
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
      "))
    ),
    div(class = "version-label", "System Version: 3.0.5 (Live Tracing)"),
    actionButton("btn_close_full", "全画面を閉じる", class = "btn-danger", style = "margin-bottom: 15px;"),
    fluidRow(
      box(width = 3, title = "1. 描画ツール", status = "primary", solidHeader = TRUE,
          actionButton("btn_pan", HTML("移動 (Pan) <i class='fa fa-arrows-alt pull-right'></i>"), class="btn-drawing"),
          actionButton("btn_line", HTML("トレンド線 <i class='fa fa-slash pull-right'></i>"), class="btn-drawing"),
          actionButton("btn_hline", HTML("水平線 － <i class='pull-right'></i>"), class="btn-drawing"),
          actionButton("btn_vline", HTML("垂直線 ‖ <i class='pull-right'></i>"), class="btn-drawing"),
          actionButton("btn_rect", HTML("矩形 (□) <i class='fa fa-square-o pull-right'></i>"), class="btn-drawing"),
          actionButton("btn_circle", HTML("円 (○) <i class='fa fa-circle-o pull-right'></i>"), class="btn-drawing"),
          actionButton("btn_tri", HTML("三角形 (Δ) ▲ <i class='pull-right'></i>"), class="btn-drawing"),
          actionButton("btn_text", HTML("文字配置 (T) A <i class='pull-right'></i>"), class="btn-drawing"),
          actionButton("btn_channel", HTML("平行線 (Channel) ‖ <i class='pull-right'></i>"), class="btn-drawing")
      ),
      box(width = 2, title = "2. スタイル", status = "success", solidHeader = TRUE,
          selectInput("style_color", "色", choices = c("黒" = "black", "赤" = "red", "青" = "blue")),
          selectInput("style_width", "太さ", choices = c("細(1)" = 1, "中(2)" = 2, "太(3)" = 3))
      ),
      box(width = 2, title = "3. 修正・文字", status = "warning", solidHeader = TRUE,
          div(style="display: flex; gap: 5px;",
              actionButton("btn_undo", "戻す", width = "100%", class="btn-warning"),
              actionButton("btn_redo", "進む", width = "100%", class="btn-success")
          ),
          br(),
          actionButton("btn_reset", "表示リセット", width = "100%", class="btn-info", style="margin-bottom: 5px;"),
          actionButton("btn_clear", "全消去", width = "100%", class="btn-danger")
      ),
      box(width = 5, title = "チャート設定", status = "info", solidHeader = TRUE,
          fluidRow(
            column(6, selectInput("data_high", "上位:", choices = NULL)),
            column(6, selectInput("data_low", "下位:", choices = NULL))
          ),
          radioButtons("display_mode", NULL, choices = c("上位", "下位"), inline = TRUE),
          checkboxInput("auto_wave", "自動波動カウント", value = TRUE),
          checkboxInput("show_fractal", "フラクタル表示", value = FALSE),
          uiOutput("status_ui")
      )
    ),
    fluidRow(
      box(width = 12, plotlyOutput("main_chart", height = "600px"))
    )
  )
)