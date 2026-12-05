# ---- Data 1: 첫 주에 오래 머문 곡은 더 멀리 퍼질까? (RQ 1–3) -----------------------
# app.R이 Data 2 준비(ko(), LANG_COLORS, iso3_of, GEO_LAYOUT, L, add_geo_route, bridge)를 마친 뒤 source()한다.
# 앱은 모형을 새로 적합하지 않는다. 지금까지 분석한 결과만 data1/의 rds 두 개에서 읽는다.
# (만드는 코드: build/build_team_data1.R, build/build_data1_firstweek.R)
# 화면 문구는 통계 용어 없이 쓴다. 전문 수치는 맨 아래 "통계를 아는 사람용" 접기에만 둔다.

d1_path <- "data1/data1_story.rds"
d1w_path <- "data1/data1_firstweek.rds"   # 첫 주 분석 (만드는 코드: build/build_data1_firstweek.R)
d1_ready <- file.exists(d1_path) && file.exists(d1w_path)
if (d1_ready) { D1 <- readRDS(d1_path); W <- readRDS(d1w_path) }
source("data1_audio_module.R", local = FALSE)

# 색: 진한 초록 = 멀리 퍼진 곡, 황색 = 오래 남은 날·소리, 옅은 초록 = 비교 기준.
D1_SPREAD <- "#14633F"
D1_STAY <- "#E3A21A"
D1_GRAY <- "#A9CDB8"
D1_SOUND <- "#E3A21A"
d1_pct <- function(x) sprintf("%.0f%%", 100 * x)
d1_muted <- function(...) p(class = "text-muted", ...)

if (d1_ready) {
  d1_songs <- D1$songs
  d1_n <- nrow(d1_songs)
  d1_bridge_choices <- setNames(D1$bridge_ids, sprintf("%s · %s (%s에서 시작)",
    d1_songs$title[match(D1$bridge_ids, d1_songs$id)], d1_songs$artist[match(D1$bridge_ids, d1_songs$id)],
    ko(d1_songs$first_country[match(D1$bridge_ids, d1_songs$id)])))
  d1_pc_share <- diff(c(0, D1$variance$cumulative[1:5]))
  d1_pc_choices <- setNames(paste0("PC", 1:5), sprintf("소리 축 %d (소리 차이의 %.0f%%)", 1:5, 100 * d1_pc_share))
}

d1_song <- function(id) d1_songs[d1_songs$id == id, ][1, ]

# 평면 지도: 처음 차트에 오른 시기별로 나라를 칠한다 (첫날 나라 = 황색, 늦을수록 옅은 초록)
D1_PERIODS <- c("첫날 나라", "2–7일", "8–30일", "31–60일", "61–90일")
D1_PERIOD_COLORS <- c("#E3A21A", "#0A3D2A", "#1F7A4D", "#6DB38A", "#BFDFCB")
D1_FLAT_GEO <- list(projection = list(type = "equirectangular"), showframe = FALSE, showcoastlines = FALSE,
                    showland = TRUE, landcolor = "#EEF1EF", showcountries = TRUE, countrycolor = "white",
                    lonaxis = list(range = c(-170, 180)), lataxis = list(range = c(-56, 80)))

# ROC-AUC 점수 막대. 0.5는 무작위 순위와 같은 기준이다.
d1_score_bars <- function(labels, scores, colors, title) {
  f <- factor(labels, levels = rev(labels))
  plot_ly(y = f, x = 100 * scores - 50, base = 50, type = "bar", orientation = "h", marker = list(color = colors),
          text = sprintf("%.3f", scores), textposition = "outside", cliponaxis = FALSE,
          hovertext = sprintf("%s<br>ROC-AUC %.3f", labels, scores), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 60, l = 10), xaxis = list(title = "ROC-AUC (0.5 = 무작위 순위)", range = c(50, 100), tickvals = c(50, 60, 70, 80, 90, 100), ticktext = c("0.5", "0.6", "0.7", "0.8", "0.9", "1.0")),
           yaxis = list(title = "", automargin = TRUE))
}

# ---- 첫 주 분석 (RQ 1–3) 그림 -----------------------------------------------------
D1_WEEK_COLORS <- c("#A9CDB8", D1_SPREAD)   # 1–3일 / 4–7일

# 막대 두세 개 비교. labels 순서 그대로 왼쪽부터.
d1_columns <- function(labels, values, text, colors, title, xtitle, ytitle) {
  plot_ly(x = factor(labels, levels = labels), y = values, type = "bar", marker = list(color = colors),
          text = text, textposition = "outside", cliponaxis = FALSE, hovertext = paste0(labels, "<br>", text), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 60), xaxis = list(title = xtitle),
           yaxis = list(title = ytitle, range = c(0, 1.2 * max(values))), showlegend = FALSE)
}

# 차이(점)와 그럴듯한 범위(선). 세로 점선 0 = 차이 없음.
d1_range <- function(labels, est, lo, hi, fmt, title, xtitle) {
  f <- factor(labels, levels = rev(labels))
  plot_ly(y = f, x = est, type = "scatter", mode = "markers+text", marker = list(size = 13, color = D1_SPREAD),
          error_x = list(type = "data", symmetric = FALSE, array = hi - est, arrayminus = est - lo, color = "#A9CDB8", thickness = 3),
          text = sprintf(fmt, est), textposition = "top center", cliponaxis = FALSE,
          hovertext = sprintf(paste0("%s<br>차이 ", fmt, " (그럴듯한 범위 ", fmt, " ~ ", fmt, ")"), labels, est, lo, hi), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 60, l = 10),
           xaxis = list(title = xtitle, range = c(min(0, lo), max(hi)) + c(-0.12, 0.12) * (max(hi) - min(0, lo)), zeroline = FALSE),
           yaxis = list(title = "", automargin = TRUE),
           shapes = list(list(type = "line", x0 = 0, x1 = 0, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dot", color = "#888"))))
}

d1w_model_labels <- c("아무 조건도 안 맞춤", "+ 첫날 재생 수·시작 나라", "+ 아티스트의 직전 곡 수", "+ 음반사(레이블)")
d1w_auc_labels <- c("첫 주에 차트에 있던 날 수만", "첫날 조건 (재생 수·나라·아티스트·음반사)", "+ 첫 주에 차트에 있던 날 수",
                    "첫날 조건 + 2–7일에 새로 간 나라", "위 정보 + 첫 주에 차트에 있던 날 수")

# Data 1 탭에만 적용하는 양식 (다른 탭에는 영향 없음)
D1_CSS <- "
.d1-page { max-width: 1080px; margin: 0 auto; padding-bottom: 80px; color: #26312B; }
.d1-block { padding: 96px 0 24px; border-top: 1px solid #E5EAE7; }
.d1-block.first { padding-top: 48px; border-top: 0; }
.d1-block h2 { margin: 0 0 40px; font-weight: 700; }
.d1-block h3 { margin: 80px 0 32px; font-weight: 700; }
.d1-page p.d1-key { font-size: 19px; margin-top: 32px; color: #0A3D2A; }
.d1-page .help-block { font-size: 13px; margin-top: 12px; }
.d1-page .well { background: #F4F8F5; border: 0; box-shadow: none; padding: 24px 28px; }
.d1-page .well h2 { margin: 8px 0 0; }
.d1-page .well h3 { margin: 8px 0; }
.d1-page .gtitle { fill: #0A3D2A !important; font-weight: 700 !important; }
.d1-page details { margin: 16px 0; }
"
d1_note <- function(...) helpText(...)
d1_key <- function(...) p(class = "d1-key", ...)
d1_block <- function(title, ..., first = FALSE) div(class = paste("d1-block", if (first) "first"), h2(title), ...)
d1_stat <- function(title, value) column(4, wellPanel(h4(title), h2(value)))

# ---- 화면 ------------------------------------------------------------------------
data1_ui <- function() {
  if (!d1_ready) return(tagList(h3("Data 1 결과 파일(data1/data1_story.rds, data1_firstweek.rds)을 찾을 수 없습니다.")))
  g <- W$groups; m4 <- W$models[4, ]; q <- W$quiet_fit; r <- W$recon; au <- W$auc
  sp <- W$spread$mean_cumulative_markets[c(1, 7, 90)]
  all_n <- fmt_int(sum(r$tracks))
  div(class = "d1-page",
    tags$style(HTML(D1_CSS)),

    d1_block("첫 주에 오래 머문 곡은 더 멀리 퍼질까?", first = TRUE,
      fluidRow(
        d1_stat("분석한 곡", fmt_int(W$n)),
        d1_stat("새 나라 진입: 첫 주 1–3일", sprintf("%.1f%%", 100 * g$any_new[1])),
        d1_stat("새 나라 진입: 첫 주 4–7일", sprintf("%.1f%%", 100 * g$any_new[2]))),
      d1_note("새 나라: 8–90일째에 처음 차트에 오른 나라")),

    d1_block("오래 남은 곡이 더 퍼진다, 당연한 소리일까?",
      plotlyOutput("d1w_recon", height = "380px"),
      d1_key(sprintf("그냥 비교하면 평균 %.1f → %.1f곳, 하지만 한가운데 곡(중앙값)은 그대로 %g곳", r$mean_markets[1], r$mean_markets[4], r$median_markets[4])),
      d1_note(sprintf("전체 곡 %s곡(팀 분석) · 단순 비교 · 같은 90일 안이라 무엇이 먼저인지 알 수 없음", all_n)),
      h3("그래서 첫 7일과 그 뒤를 나눴습니다"),
      plotlyOutput("d1w_spread", height = "380px"),
      d1_key(sprintf("곡당 평균 진입 국가: 첫날 %.2f곳 → 7일 %.2f곳 → 90일 %.2f곳", sp[1], sp[2], sp[3])),
      d1_note(sprintf("전체 곡 %s곡(팀 분석) · 아래 RQ 1–3은 신곡의 첫 7일과 8–90일을 비교", all_n))),

    d1_block("RQ 1 · 첫 주에 한 나라 차트에 오래 머문 곡은 다른 나라 차트에도 더 많이 갈까?",
      h3("첫 주에 특정 나라의 차트에 1–3일 머문 곡과 4–7일 머문 곡", style = "margin-top:0"),
      plotlyOutput("d1w_group_mean", height = "400px"),
      d1_key(sprintf("새 나라 수 평균 %.2f곳 → %.2f곳", g$mean[1], g$mean[2])),
      d1_note(sprintf("신곡 %s곡", fmt_int(W$n))),
      h3("첫날 출발 조건이 달라서는 아닐까?"),
      plotlyOutput("d1w_models", height = "380px"),
      d1_key(sprintf("비슷한 곡끼리 비교해도 차이가 남음: 하루당 %+.3f곳 → %+.3f곳", W$models$est[1], m4$est)),
      d1_note(sprintf("맞춘 조건: 첫날 재생 수, 시작 나라, 아티스트의 직전 곡 수, 음반사(레이블) · 신곡 %s곡 · 점은 추정치, 선은 그럴듯한 범위", fmt_int(W$n_same)))),

    d1_block("RQ 2 · 첫 주에 벌써 다른 나라로 번지기 시작해서는 아닐까?",
      fluidRow(column(5, plotlyOutput("d1w_early", height = "380px")), column(7, plotlyOutput("d1w_quiet", height = "380px"))),
      d1_key(sprintf("2–7일에 퍼지지 않은 곡만 보면 차이는 %+.3f곳에서 %+.3f곳으로", m4$est, q$est)),
      d1_note("줄어들지만 남음 · 상당 부분은 첫 주에 이미 시작된 확산과 겹침")),

    d1_block("RQ 3 · 이 조건들을 알아도, 첫 주에 머문 날이 예측에 도움이 될까?",
      fluidRow(column(7, plotlyOutput("d1w_auc", height = "400px")), column(5, plotlyOutput("d1w_gain", height = "400px"))),
      d1_key(sprintf("ROC-AUC %.3f → %.3f, 2–7일 확산까지 알면 %.3f → %.3f", au$auc[2], au$auc[3], au$auc[4], au$auc[5])),
      d1_note("ROC-AUC는 정답률이 아니라 퍼진 곡을 위에 놓는 능력 (0.5 = 무작위 순위)")),

    div(class = "d1-block",
    h3("4. 확산된 곡은 음향 특성이 다를까?"),
    h4("① PCA 분석 및 해석"),
    d1_muted(sprintf("분석 %s곡 · 원본 음향 변수 %s개 · 전처리 후 %s개 · 90%% 보존 주성분 %s개 · 누적 설명 분산 %.1f%%",
      fmt_int(nrow(audio$songs)), fmt_int(D1$audio_counts$raw_features), fmt_int(nrow(audio$loadings)), audio_k, 100 * audio$variance$cumulative[audio_k])),
    fluidRow(
      column(7, plotlyOutput("di_variance", height = "390px")),
      column(5, selectInput("di_pc", "범주별 기여를 볼 주성분", choices = audio_pc, selected = "PC1"),
             plotlyOutput("di_loading_family", height = "390px"))),
    d1_muted("주파수 대역을 여러 구간으로 나누고 각 구간의 평균·변동을 기록해 주파수 관련 변수가 많습니다. 진한 막대가 연한 막대보다 길면 해당 PC에서 변수 개수에 비해 기여가 큰 범주입니다. 이는 인기나 확산에 대한 영향이 아닙니다."),
    h4("② 확산곡과 미확산곡 비교"),
    fluidRow(column(4, selectInput("d1_ax_x", "가로축", d1_pc_choices, "PC1")),
             column(4, selectInput("d1_ax_y", "세로축", d1_pc_choices, "PC2")),
             column(4, checkboxInput("d1_audio_single", "첫 주 1개국 출발 곡", FALSE))),
    plotlyOutput("d1_sound_map", height = "500px"),
    d1_muted(sprintf("두 축이 담는 것은 소리 차이의 %.0f%%뿐입니다. 소리는 한두 가지로 요약되지 않아, 축을 바꿔 가며 확인할 수 있게 했습니다. 여기서 '퍼진 곡'은 8–90일 사이에 새 나라에 한 곳이라도 들어간 곡입니다.",
                     100 * D1$variance$cumulative[2])),
    bridge("전체 음향 패턴에서는 확산곡의 뚜렷한 공통점을 발견하지 못했습니다. 그렇다면 개별 음향 특성은 음악의 인기와 국가 간 확산에 어떤 관계를 가질까요?"),
    h3("5. 어떤 음향 특성이 음악의 인기와 확산에 관련될까?"),
    h4("① 음향 특성과 글로벌 인기의 관계"),
    plotlyOutput("di_global_forest", height = "540px"),
    d1_muted("대표 음향 변수 11개의 조정된 관련성과 95% 신뢰구간입니다. 소리 시작 빈도는 새로운 음이나 박자가 시작되는 빈도로, 곡의 빠르기(BPM)와는 다릅니다. 1표준편차 높을 때 관측된 Global 90일 스트리밍이 약 41% 높은 방향이었습니다 (FDR q=0.028). 원인이라는 뜻은 아닙니다."),
    plotlyOutput("di_global_onset", height = "390px"),
    h4("② 음향 특성과 국가 간 확산의 관계"),
    fluidRow(column(4, selectInput("di_sample", "분석 표본", c("전체 곡", "첫 주 1개국 차트 곡"))), column(4, selectInput("di_outcome", "결과", c("진입곡의 추가 국가 수", "새 국가 진입 여부"), selected = "진입곡의 추가 국가 수")), column(4, selectInput("di_stage", "보정 수준", c("배경 보정", "첫 주 반응 추가"), selected = "첫 주 반응 추가"))),
    uiOutput("di_expansion_n"), plotlyOutput("di_expansion_forest", height = "540px"), uiOutput("di_expansion_result"),
    d1_muted("소리의 밝기는 고음 성분이 상대적으로 얼마나 강한지를 나타냅니다. 전체 곡에서 첫 주 반응까지 고려하면 새 국가에 진입한 곡의 추가 국가 수와 음의 관계를 보였습니다. 새 국가 진입 여부는 다중검정 보정 뒤 뚜렷한 음향 변수가 없었습니다. 선택한 표본·결과·보정 수준에 따라 위 그림의 색과 값이 달라집니다."),
    h4("③ 무엇을 알면 확산될 곡을 예측할 수 있을까?"),
    h5("전체 차트 데이터"),
    plotlyOutput("d1_score_big", height = "350px"),
    d1_muted(sprintf("2017년 1–10월 곡 %s곡으로 학습하고, 2018년 1–3월 곡 %s곡으로 ROC-AUC를 확인했습니다.",
                     fmt_int(D1$split$n[D1$split$role == "train"]), fmt_int(D1$split$n[D1$split$role == "validation"]))),
    h5("음향 데이터가 매칭된 곡"),
    selectInput("di_cv_sample", "예측 분석 표본", c("전체 곡", "첫 주 1개국 차트 곡"), selected = "전체 곡"),
    plotlyOutput("di_cv", height = "400px"), uiOutput("di_cv_result"),
    d1_muted("A: 연도·최초 시장, B: A+첫 주 차트 반응, C: B+대표 음향 11개, D: B+전체 음향 PCA입니다. 같은 곡을 아티스트별로 분리한 5-fold 교차검증으로 비교했습니다. ROC-AUC는 퍼진 곡을 미확산곡보다 위에 놓는 능력, PR-AUC는 퍼진 곡을 찾을 때 정밀도와 재현율을 함께 본 값입니다. 새 국가 진입곡이 적어 두 지표를 함께 봅니다. 전체 차트와 음향 매칭 곡은 표본·검증 방식이 달라 점수를 직접 비교하지 않습니다."),
    bridge("➜ 퍼질 곡을 알려준 것은 소리가 아니라 첫 주에 실제로 일어난 일이었습니다. 그럼 곡은 어느 나라로 건너갈까요?")),

    d1_block("곡은 어느 나라로 갔을까?",
      fluidRow(column(8, selectInput("d1_bridge_song", "곡 고르기", d1_bridge_choices, width = "100%")),
               column(4, uiOutput("d1_bridge_cards"))),
      plotlyOutput("d1_bridge_map", height = "460px"),
      d1_note("황색 첫날 나라 · 초록은 옅을수록 늦게 진입 · 회색 90일 내 미진입")),

    d1_block("분석 대상",
      p(sprintf("신곡 첫 차트 진입일 %s ~ %s", W$period[1], W$period[2])),
      d1_note("관측된 연관성이며 인과효과가 아닙니다."),
    tags$details(tags$summary(strong("자료와 한계")), tags$ul(
      tags$li(sprintf("신곡 분석: 발매 1일 전–30일 후에 한 나라 차트에 처음 오른 2017–2018년 발매곡. 처음 오른 날은 %s ~ %s입니다.", W$period[1], W$period[2])),
      tags$li("2017–2018년 Spotify 나라별 일간 차트(59개 나라, Global 차트는 나라 수에서 뺌). 곡은 Spotify 곡 번호로 구분했고, 처음 차트에 오른 날부터 90일을 모두 볼 수 있는 곡만 썼습니다."),
      tags$li("나라마다 차트를 기록하기 시작한 날이 달라, 기록이 없는 날을 '차트에 없었던 날'로 세지 않았습니다."),
      tags$li("마지막 지도의 곡 목록에서는 전 세계 동시 발매곡을 뺐습니다(시차 때문에 한 나라에서 먼저 시작한 것처럼 보임)."),
      tags$li("같은 곡이 리믹스·재발매로 다른 곡 번호를 가진 경우는 따로 셉니다."),
      tags$li("RQ 1–3의 결과는 함께 나타나는 경향이며, 원인과 결과를 증명하지 않습니다."),
      tags$li(sprintf("음향 분석은 음향 자료가 붙은 곡(차트 곡의 %.0f%%)만 봅니다. 유명한 곡에 음향 자료가 더 많이 있을 수 있어 전체 곡으로 넓혀 말할 수 없습니다.",
                      100 * D1$audio_counts$matched / D1$audio_counts$chart_tracks)))),
    tags$details(tags$summary(strong("통계를 아는 사람용: 자세한 숫자와 방법")),
      tags$ul(
        tags$li("RQ 1·2 신곡 분석: 8–90일 신규 진입 국가 수를 첫 7일 중 최초 시장 차트 등장일 수에 회귀(OLS). 보정 log(첫날 스트리밍)+최초 시장 고정효과 → log(1+직전 90일 곡 수) → 레이블 고정효과. 95% 구간은 아티스트 군집."),
        tags$li("RQ 3 신곡 분석: 릿지 로지스틱, 아티스트 단위 5겹 교차검증 ROC-AUC. 구간은 아티스트 부트스트랩 1,000회."),
        tags$li("소리를 더한 예측: 아티스트 분리 5겹 교차검증 ROC-AUC. A=연도·최초 시장, B=A+첫 주 차트 반응, C=B+대표 음향 11개, D=B+학습 자료에서 계산한 전체 음향 PCA."),
        tags$li("RQ 3 전체 곡: 릿지 로지스틱, 학습 2017-01-02~10-03, 시간 간격(purge) 뒤 검증 2018-01-01~04-02의 ROC-AUC. 테스트 집단은 쓰지 않음."),
        tags$li("소리 지도: Essentia 음향 특징 830개 표준화 PCA. 두 축은 전체 주성분 중 선택한 PC 점수이며, 점 하나는 한 곡입니다."))))
  )
}

# ---- 서버 ------------------------------------------------------------------------
data1_server <- function(input, output, session) {
  insight_server(input, output)
  if (!d1_ready) return(invisible(NULL))

  # RQ 1
  output$d1w_spread <- renderPlotly({
    z <- W$spread
    plot_ly(z, x = ~calendar_day, y = ~mean_cumulative_markets, type = "scatter", mode = "lines", line = list(color = D1_SPREAD, width = 3),
            text = ~sprintf("%d일째: 곡당 평균 %.2f곳", calendar_day, mean_cumulative_markets), hoverinfo = "text") %>%
      layout(title = sprintf("곡당 평균 들어간 나라 수 (누적, n=%s곡)", fmt_int(z$cohort_tracks[1])), margin = list(t = 50),
             xaxis = list(title = "처음 차트에 오른 날부터 며칠째 (첫날 = 1)", tickvals = c(1, 7, 30, 60, 90)),
             yaxis = list(title = "나라 수"),
             shapes = list(list(type = "line", x0 = 7, x1 = 7, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dot", color = D1_STAY))))
  })
  d1w_days <- "첫 7일 중 처음 오른 나라 차트에 있던 날"
  output$d1w_group_mean <- renderPlotly({
    g <- W$groups
    d1_columns(g$group, g$mean, sprintf("%.2f곳 (%s곡)", g$mean, fmt_int(g$n)), D1_WEEK_COLORS,
               "8–90일째 새로 들어간 나라 수 (평균)", d1w_days, "나라 수")
  })
  output$d1w_recon <- renderPlotly({
    r <- W$recon
    x <- factor(paste0(c("1–7", "8–30", "31–60", "61–90"), "일"), levels = paste0(c("1–7", "8–30", "31–60", "61–90"), "일"))
    plot_ly(x = x, y = r$mean_markets, type = "bar", name = "평균", marker = list(color = D1_SPREAD),
            text = sprintf("%.1f", r$mean_markets), textposition = "outside", cliponaxis = FALSE,
            hovertext = sprintf("%s: 평균 %.1f곳 (%s곡)", x, r$mean_markets, fmt_int(r$tracks)), hoverinfo = "text") %>%
      add_trace(y = r$median_markets, name = "한가운데 곡 (중앙값)", marker = list(color = "#A9CDB8"),
                text = sprintf("%g", r$median_markets), hovertext = sprintf("%s: 중앙값 %g곳", x, r$median_markets)) %>%
      layout(barmode = "group", title = "차트에 남은 날별 들어간 나라 수", margin = list(t = 50, b = 90),
             xaxis = list(title = "90일 중 차트에 있던 날"), yaxis = list(title = "나라 수", range = c(0, 1.2 * max(r$mean_markets))),
             legend = list(orientation = "h", y = -0.28, x = 0))
  })
  # RQ 2
  output$d1w_models <- renderPlotly({
    z <- W$models
    d1_range(d1w_model_labels, z$est, z$lo, z$hi, "%+.3f", "첫 주에 하루 더 머물 때, 새 나라 수의 차이", "8–90일째 새 나라 수의 차이 (곳)")
  })
  output$d1w_early <- renderPlotly({
    z <- W$early
    d1_columns(c("안 퍼짐", "이미 퍼짐"), 100 * z$any_new, sprintf("%.1f%% (%s곡 중)", 100 * z$any_new, fmt_int(z$n)), c(D1_GRAY, D1_SPREAD),
               "8–90일째 새 나라에 간 곡", "2–7일째에 다른 나라로", "곡 비율 (%)")
  })
  output$d1w_quiet <- renderPlotly({
    z <- rbind(W$models[4, c("est", "lo", "hi")], W$quiet_fit)
    d1_range(c(sprintf("전체 (%s곡)", fmt_int(W$n_same)), sprintf("2–7일에 안 퍼진 곡 (%s곡)", fmt_int(W$n_quiet))),
             z$est, z$lo, z$hi, "%+.3f", "하루 더 머물 때의 차이 (조건 모두 맞춤)", "새 나라 수의 차이 (곳)")
  })

  # RQ 3
  output$d1w_auc <- renderPlotly({
    d1_score_bars(d1w_auc_labels, W$auc$auc, c(D1_GRAY, D1_GRAY, D1_SPREAD, D1_GRAY, D1_SPREAD),
                  sprintf("신곡: 퍼질 곡의 순위를 구분하는 ROC-AUC (n=%s곡)", fmt_int(W$n_auc)))
  })
  output$d1w_gain <- renderPlotly({
    z <- W$gain
    d1_range(c("첫날 조건에 더할 때", "2–7일 확산까지 알 때"), 100 * z$diff, 100 * z$lo, 100 * z$hi, "%+.1f",
             "첫 주 머문 날을 더해 오른 폭", "ROC-AUC 차이 (%p)")
  })

  # 더 알아보기: 소리 지도
  d1_audio <- reactive(if (isTRUE(input$d1_audio_single)) D1$audio[D1$audio$one_country, ] else D1$audio)
  output$d1_sound_map <- renderPlotly({
    a <- d1_audio(); req(input$d1_ax_x, input$d1_ax_y)
    fig <- plot_ly()
    groups <- list(list(0, "퍼지지 않은 곡", D1_GRAY, 0.45), list(1, "퍼진 곡", D1_SPREAD, 0.9))
    for (g in groups) {
      d <- a[a$expanded == g[[1]], ]
      fig <- fig %>% add_trace(type = "scatter", mode = "markers", x = d[[input$d1_ax_x]], y = d[[input$d1_ax_y]],
                               name = sprintf("%s (%s곡)", g[[2]], fmt_int(nrow(d))),
                               marker = list(size = 7, color = g[[3]], opacity = g[[4]], line = list(color = "white", width = 0.5)),
                               text = sprintf("%s · %s<br>8–90일 새 나라 %d곳", d$title, d$artist, d$new_after), hoverinfo = "text")
    }
    # 소리가 아주 특이한 몇 곡 때문에 나머지가 한쪽에 몰리지 않도록, 가운데 99% 곡이 보이게 축 범위를 잡는다.
    span <- function(v) { q <- stats::quantile(v, c(0.005, 0.995)); q + c(-1, 1) * 0.08 * diff(q) }
    rx <- span(a[[input$d1_ax_x]]); ry <- span(a[[input$d1_ax_y]])
    hidden <- sum(a[[input$d1_ax_x]] < rx[1] | a[[input$d1_ax_x]] > rx[2] | a[[input$d1_ax_y]] < ry[1] | a[[input$d1_ax_y]] > ry[2])
    fig %>% layout(title = sprintf("소리 지도: 가까운 점일수록 소리가 비슷함 (n=%s곡)", fmt_int(nrow(a))), margin = list(t = 50, b = 100),
                   xaxis = list(title = names(d1_pc_choices)[d1_pc_choices == input$d1_ax_x], zeroline = FALSE, range = rx),
                   yaxis = list(title = names(d1_pc_choices)[d1_pc_choices == input$d1_ax_y], zeroline = FALSE, range = ry),
                   legend = list(orientation = "h", y = -0.2, x = 0),
                   annotations = list(list(x = 1, y = 1, xref = "paper", yref = "paper", xanchor = "right", showarrow = FALSE,
                                           text = sprintf("소리가 아주 특이한 %d곡은 그림 밖", hidden), font = list(color = "#666", size = 11))))
  })
  # 전체 차트 곡의 시간 분리 검증 ROC-AUC
  output$d1_score_big <- renderPlotly({
    d1_score_bars(c("첫날에 알 수 있는 정보", "+ 첫 주에 차트에 있던 날 수", "+ 첫 주에 새로 들어간 나라 수", "+ 첫 주 정보 둘 다"),
                  D1$predict_big$score, c(D1_GRAY, D1_SPREAD, D1_SPREAD, D1_SPREAD),
                  sprintf("전체 곡: 2018년 초 곡으로 확인 (n=%s곡)", fmt_int(D1$split$n[D1$split$role == "validation"])))
  })
  # Data 2로: 출발 나라 → 새 나라, 같은 말 / 다른 말
  d1_bridge <- reactive({
    req(input$d1_bridge_song)
    id <- as.numeric(input$d1_bridge_song)
    e <- D1$entries[D1$entries$song_id == id, ]
    origin <- e$country[e$lag_day == 0][1]
    later <- e[e$lag_day > 0, ]
    later <- later[order(later$lag_day), ]
    if (lang_ready) {
      pr <- L$pairs[L$pairs$source_market == origin, ]
      later$shared <- pr$shared_official_language[match(later$country, pr$target_market)]
      later$migration <- pr$migration_flow_estimate[match(later$country, pr$target_market)]
      others <- setdiff(D1$markets59, origin)
      base <- mean(pr$shared_official_language[match(others, pr$target_market)], na.rm = TRUE)
    } else {
      later$shared <- NA; later$migration <- NA; base <- NA
    }
    list(id = id, origin = origin, later = later, base = base)
  })
  output$d1_bridge_cards <- renderUI({
    b <- d1_bridge(); l <- b$later
    if (all(is.na(l$shared))) return(NULL)
    wellPanel(h5(sprintf("새로 들어간 %d곳 중 같은 말을 쓰는 나라 (출발: %s)", nrow(l), ko(b$origin))),
              h3(sprintf("%d곳 (%s)", sum(l$shared == 1, na.rm = TRUE), d1_pct(mean(l$shared == 1, na.rm = TRUE)))),
              p(class = "text-muted", sprintf("비교: 59개 나라 전체에서 같은 말을 쓰는 나라는 %s", d1_pct(b$base))))
  })
  output$d1_bridge_map <- renderPlotly({
    b <- d1_bridge(); l <- b$later; s <- d1_song(b$id)
    x <- data.frame(country = c(b$origin, l$country), day = c(1, l$lag_day + 1), shared = c(NA, l$shared))
    x$period <- cut(x$day, c(0, 1, 7, 30, 60, 90), D1_PERIODS)
    x$tip <- ifelse(x$day == 1, sprintf("%s · 첫날 나라", ko(x$country)),
                    sprintf("%s · %d일째에 처음 오름%s", ko(x$country), x$day,
                            ifelse(is.na(x$shared), "", paste0("<br>출발 나라와 ", LANG_NAMES[x$shared + 1]))))
    fig <- plot_ly()
    for (k in seq_along(D1_PERIODS)) {
      d <- x[x$period == D1_PERIODS[k], ]
      if (!nrow(d)) next
      codes <- unname(iso3_of[d$country])
      # 나라 칠하기 + 홍콩·싱가포르처럼 작은 나라도 보이도록 점 표시
      fig <- fig %>%
        add_trace(type = "choropleth", locations = codes, locationmode = "ISO-3", z = rep(1, nrow(d)),
                  colorscale = list(c(0, D1_PERIOD_COLORS[k]), c(1, D1_PERIOD_COLORS[k])), showscale = FALSE,
                  marker = list(line = list(color = "white", width = 0.5)), text = d$tip, hoverinfo = "text",
                  legendgroup = D1_PERIODS[k], showlegend = FALSE) %>%
        add_trace(type = "scattergeo", mode = "markers", locations = codes, locationmode = "ISO-3", name = D1_PERIODS[k],
                  marker = list(size = 9, color = D1_PERIOD_COLORS[k], line = list(color = "#17211B", width = 1)),
                  text = d$tip, hoverinfo = "text", legendgroup = D1_PERIODS[k], showlegend = TRUE)
    }
    fig %>% layout(title = sprintf("%s · %s: %s에서 출발해 90일 안에 새로 들어간 나라 %d곳 (n=1곡)", s$title, s$artist, ko(b$origin), nrow(l)),
                   geo = D1_FLAT_GEO, margin = list(l = 0, r = 0, t = 45, b = 30),
                   legend = list(orientation = "h", y = -0.02, x = 0.5, xanchor = "center"))
  })


}
