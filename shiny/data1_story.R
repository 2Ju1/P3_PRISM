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

# 색: 청록 = 멀리 퍼진 곡, 갈색 = 오래 남았지만 퍼지지 않은 곡. 회색 = 비교 기준.
D1_SPREAD <- "#008080"
D1_STAY <- "#C0702A"
D1_GRAY <- "#AEB8BC"
D1_SOUND <- "#7A6FB0"
# 조건을 하나씩 맞추는 단계 (B, C, D는 저장된 곡선이 있고, E는 차이만 계산돼 있다)
D1_STEPS <- c(B = "첫날 재생 수·나라 수를 맞춤", C = "+ 아티스트·레이블이 전에 차트에 올린 곡 수",
              D = "+ 출발 나라·시기", E = "+ 아티스트가 전에 들어갔던 나라 수")
D1_RANK_TICKS <- list(tickvals = c(0.05, 0.2, 0.5, 0.8, 0.95),
                      ticktext = c("최상위<br>(약 10위)", "약 40위", "약 100위", "약 160위", "최하위<br>(약 190위)"))
d1_pct <- function(x) sprintf("%.0f%%", 100 * x)
d1_muted <- function(...) p(class = "text-muted", ...)

if (d1_ready) {
  d1_songs <- D1$songs
  d1_n <- nrow(d1_songs)
  d1_eff <- function(rq, step) D1$effects[D1$effects$rq == rq & D1$effects$step == step, ][1, ]
  d1_pair_choices <- setNames(seq_len(nrow(D1$pairs)), D1$pairs$label)
  d1_bridge_choices <- setNames(D1$bridge_ids, sprintf("%s · %s (%s에서 시작)",
    d1_songs$title[match(D1$bridge_ids, d1_songs$id)], d1_songs$artist[match(D1$bridge_ids, d1_songs$id)],
    ko(d1_songs$first_country[match(D1$bridge_ids, d1_songs$id)])))
  d1_pc_share <- diff(c(0, D1$variance$cumulative[1:5]))
  d1_pc_choices <- setNames(paste0("PC", 1:5), sprintf("소리 축 %d (소리 차이의 %.0f%%)", 1:5, 100 * d1_pc_share))
}

d1_song <- function(id) d1_songs[d1_songs$id == id, ][1, ]

# 한 곡이 며칠째에 어느 나라에 처음 들어갔는지 (첫날 나라 = 별)
d1_song_map <- function(id, upto, color) {
  e <- D1$entries[D1$entries$song_id == id & D1$entries$lag_day <= upto, ]
  e <- e[order(e$lag_day), ]
  s <- d1_song(id)
  origin <- e[e$lag_day == 0, ]
  later <- e[e$lag_day > 0, ]
  plot_ly() %>%
    add_trace(type = "scattergeo", mode = "markers", locations = unname(iso3_of[later$country]), locationmode = "ISO-3",
              marker = list(size = 9, color = color, opacity = 0.85, line = list(color = "white", width = 1)),
              text = sprintf("%s · %d일째에 처음 오름", ko(later$country), later$lag_day), hoverinfo = "text", showlegend = FALSE) %>%
    add_trace(type = "scattergeo", mode = "markers", locations = unname(iso3_of[origin$country]), locationmode = "ISO-3",
              marker = list(size = 15, color = "#222", symbol = "star"),
              text = sprintf("%s · 첫날", ko(origin$country)), hoverinfo = "text", showlegend = FALSE) %>%
    layout(title = list(text = sprintf("<b>%s</b> · %s<br><sup>%d일째까지 새로 들어간 나라 %d곳 (★ = 첫날 나라)</sup>",
                                       s$title, s$artist, upto, nrow(later)), font = list(size = 15)),
           geo = GEO_LAYOUT, margin = list(l = 0, r = 0, t = 60, b = 0))
}

# 두 곡의 '들어간 나라 수'가 날마다 어떻게 늘었는지
d1_cumulative <- function(ids, colors, upto) {
  fig <- plot_ly()
  for (k in seq_along(ids)) {
    e <- D1$entries[D1$entries$song_id == ids[k], ]
    y <- vapply(0:89, function(d) sum(e$lag_day <= d), 0)
    s <- d1_song(ids[k])
    fig <- fig %>%
      add_trace(type = "scatter", mode = "lines", x = 0:89, y = y, name = s$title, line = list(color = colors[k], width = 3),
                text = sprintf("%s<br>%d일째: %d개 나라", s$title, 0:89, y), hoverinfo = "text") %>%
      add_annotations(x = 89, y = y[90], text = sprintf("<b>%s</b> %d개국", s$title, y[90]), showarrow = FALSE,
                      xanchor = "right", yanchor = "bottom", font = list(color = "#333"))
  }
  fig %>% layout(title = "들어간 나라 수가 날마다 어떻게 늘었나 (두 곡)", margin = list(t = 50),
                 xaxis = list(title = "처음 차트에 오른 뒤 며칠째", range = c(0, 90)),
                 yaxis = list(title = "차트에 오른 나라 수 (누적)", rangemode = "tozero"),
                 shapes = list(list(type = "line", x0 = upto, x1 = upto, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dot", color = "#888"))),
                 showlegend = FALSE)
}

d1_song_card <- function(id, color, tag) {
  s <- d1_song(id)
  column(6, div(style = sprintf("border-left: 6px solid %s; padding: 8px 14px; background: #F8FAFA; border-radius: 6px;", color),
    h4(tag), p(strong(s$title), " · ", s$artist),
    p(sprintf("첫날: %s 차트 %d위 (%s 한 곳)", ko(s$first_country), s$first_rank, ko(s$first_country))),
    p(sprintf("그 뒤 89일 중 차트에 있던 날: %d일", s$days_after)),
    p(strong(sprintf("새로 들어간 나라: %d곳", s$new_after)))))
}

# 조건을 맞춘 뒤 첫날 순위에 따른 결과 곡선 (가는 띠 = 그럴듯한 범위)
d1_curve <- function(rq, stage, color, ytitle, title) {
  z <- D1$curves[D1$curves$rq == rq & D1$curves$stage == stage, ]
  z <- z[order(z$value), ]
  rgb <- grDevices::col2rgb(color)
  plot_ly(z, x = ~value) %>%
    add_ribbons(ymin = ~ci_low, ymax = ~ci_high, fillcolor = sprintf("rgba(%d,%d,%d,0.18)", rgb[1], rgb[2], rgb[3]), line = list(width = 0), hoverinfo = "skip", showlegend = FALSE) %>%
    add_lines(y = ~estimate, line = list(color = color, width = 3), showlegend = FALSE,
              text = ~sprintf("첫날 차트 위치: 위에서 %.0f%%<br>%s: %.1f", 100 * value, ytitle, estimate), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 60),
           xaxis = c(list(title = "첫날 순위 (왼쪽일수록 좋음)"), D1_RANK_TICKS),
           yaxis = list(title = ytitle, rangemode = "tozero"))
}

# 단계마다 '약 40위로 시작한 곡 − 약 160위로 시작한 곡'의 차이. 가는 선 = 그럴듯한 범위.
d1_ladder <- function(rq, current, unit, title) {
  d <- D1$effects[D1$effects$rq == rq, ]
  d <- d[match(names(D1_STEPS), d$step), ]
  names_with_value <- sprintf("%s  <b>%+.1f%s</b>", unname(D1_STEPS[d$step]), d$effect, unit)
  labels <- factor(names_with_value, levels = rev(names_with_value))
  plot_ly(y = labels, x = d$effect, type = "bar", orientation = "h",
          marker = list(color = ifelse(d$step == current, D1_SPREAD, "#C9CED6")),
          error_x = list(type = "data", symmetric = FALSE, array = d$ci_high - d$effect, arrayminus = d$effect - d$ci_low, color = "#555"),
          hovertext = sprintf("%s<br>차이 %+.2f%s (그럴듯한 범위 %+.2f ~ %+.2f)", unname(D1_STEPS[d$step]), d$effect, unit, d$ci_low, d$ci_high), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 60, l = 10), xaxis = list(title = paste0("약 40위 곡 − 약 160위 곡 (", unit, ")"), zeroline = TRUE, zerolinewidth = 2),
           yaxis = list(title = "", automargin = TRUE))
}

# 맞히기 점수 막대. 50%(동전 던지기)에서 시작한다.
d1_score_bars <- function(labels, scores, colors, title) {
  f <- factor(labels, levels = rev(labels))
  plot_ly(y = f, x = 100 * scores - 50, base = 50, type = "bar", orientation = "h", marker = list(color = colors),
          text = sprintf("%.0f%%", 100 * scores), textposition = "outside", cliponaxis = FALSE,
          hovertext = sprintf("%s<br>맞히는 비율 %.1f%%", labels, 100 * scores), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 60, l = 10), xaxis = list(title = "퍼질 곡을 맞히는 비율 (50% = 동전 던지기)", range = c(50, 100)),
           yaxis = list(title = "", automargin = TRUE))
}

# ---- 첫 주 분석 (RQ 1–3) 그림 -----------------------------------------------------
D1_WEEK_COLORS <- c("#A9CDCD", D1_SPREAD)   # 1–3일 / 4–7일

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
          error_x = list(type = "data", symmetric = FALSE, array = hi - est, arrayminus = est - lo, color = "#7DB8B8", thickness = 3),
          text = sprintf(fmt, est), textposition = "top center", cliponaxis = FALSE,
          hovertext = sprintf(paste0("%s<br>차이 ", fmt, " (그럴듯한 범위 ", fmt, " ~ ", fmt, ")"), labels, est, lo, hi), hoverinfo = "text") %>%
    layout(title = title, margin = list(t = 60, l = 10),
           xaxis = list(title = xtitle, range = c(min(0, lo), max(hi)) + c(-0.12, 0.12) * (max(hi) - min(0, lo)), zeroline = FALSE),
           yaxis = list(title = "", automargin = TRUE),
           shapes = list(list(type = "line", x0 = 0, x1 = 0, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dot", color = "#888"))))
}

d1w_model_labels <- c("아무 조건도 안 맞춤", "+ 첫날 재생 수·시작 나라", "+ 아티스트의 직전 곡 수", "+ 레이블")
d1w_auc_labels <- c("첫 주에 차트에 있던 날 수만", "첫날에 알 수 있는 정보", "+ 첫 주에 차트에 있던 날 수",
                    "첫날 정보 + 2–7일에 새로 간 나라", "위 정보 + 첫 주에 차트에 있던 날 수")

# ---- 화면 ------------------------------------------------------------------------
data1_ui <- function() {
  if (!d1_ready) return(tagList(h3("Data 1 결과 파일(data1/data1_story.rds, data1_firstweek.rds)을 찾을 수 없습니다.")))
  e3 <- d1_eff("RQ3", "D"); e3x <- d1_eff("RQ3", "E")
  g <- W$groups; m4 <- W$models[4, ]; q <- W$quiet_fit; r <- W$recon; au <- W$auc
  sp <- W$spread$mean_cumulative_markets[c(1, 7, 90)]
  new_scope <- sprintf("신곡 분석: 2017–2018년에 발매되어 한 나라에서 처음 차트에 오른 %s곡", fmt_int(W$n))
  all_scope <- sprintf("전체 곡 분석: %s곡", fmt_int(sum(r$tracks)))
  card <- function(title, value, note) column(4, wellPanel(h5(title), h3(value), p(class = "text-muted", note)))
  tagList(
    h2("Data 1 · 첫 주에 오래 머문 곡은 더 멀리 퍼질까?"),
    d1_muted("자료: Spotify 나라별 일간 차트 · 질문마다 대상 곡이 다르므로 그림 아래의 곡 수를 확인하세요."),
    div(class = "alert alert-info",
        "첫 주에 처음 오른 나라의 차트에 오래 머문 신곡은 그 뒤 새 나라에 조금 더 많이 들어갔습니다. ",
        "첫날 재생 수나 레이블을 맞춰도 차이는 남지만, 첫 주에 이미 퍼지기 시작한 곡을 빼면 크게 줄어듭니다. ",
        "첫 주를 알면 퍼질 곡을 조금 더 잘 맞힐 수 있습니다."),
    fluidRow(
      card("8–90일째에 새 나라에 간 신곡: 첫 주 1–3일 → 4–7일", sprintf("%.1f%% → %.1f%%", 100 * g$any_new[1], 100 * g$any_new[2]), new_scope),
      card("조건을 모두 맞춰도, 첫 주에 하루 더 머문 곡은", sprintf("새 나라 %+.3f곳", m4$est), sprintf("100곡당 약 %.0f곳 더", 100 * m4$est)),
      card("퍼질 곡 맞히기: 첫날 정보 → 첫 주 머문 날 추가", sprintf("%s → %s", d1_pct(au$auc[2]), d1_pct(au$auc[3])), "50%는 동전 던지기")
    ),
    tags$details(tags$summary("처음 보는 분을 위한 낱말 풀이"), tags$ul(
      tags$li(strong("남은 날: "), "곡이 처음 차트에 오른 다음 날부터 89일 동안, 어느 나라 차트에든 있었던 날 수입니다."),
      tags$li(strong("새 나라: "), "전체 곡 분석에서는 첫날 뒤에 처음으로 차트에 오른 나라, 신곡 분석에서는 8–90일째에 처음 오른 나라입니다."),
      tags$li(strong("첫 주에 차트에 있던 날: "), "처음 오른 나라의 차트에 첫 7일 중 며칠 있었는지입니다."),
      tags$li(strong("첫날 순위: "), "처음 오른 날 차트에서의 위치입니다. 나라마다 차트 길이가 달라 '위에서 몇 %'로 바꿔 비교했고, 200위 차트 기준으로 몇 위쯤인지 함께 적었습니다."),
      tags$li(strong("조건을 맞춘다: "), "첫날 재생 수나 아티스트의 유명세처럼 결과에 함께 영향을 줄 만한 것이 같은 곡끼리 비교한 것처럼 계산하는 것입니다."),
      tags$li(strong("맞히는 비율: "), "퍼진 곡 하나와 퍼지지 않은 곡 하나를 무작위로 뽑아 보여줬을 때, 어느 쪽이 퍼질지 맞히는 비율입니다. 50%는 동전 던지기와 같습니다."))),

    hr(),
    h3("도입 · 비슷하게 시작한 두 곡, 90일 뒤엔?"),
    d1_muted("두 곡 모두 첫날 미국 차트 한 곳에서, 160위 아래로 시작했습니다. 그리고 둘 다 90일 거의 내내 차트에 남았습니다. 재생 버튼을 누르면 날짜가 흐릅니다."),
    fluidRow(column(6, selectInput("d1_pair", "두 곡 고르기", d1_pair_choices)),
             column(6, sliderInput("d1_day", "처음 차트에 오른 뒤 며칠째까지 볼까요?", 0, 89, 89, step = 1,
                                   animate = animationOptions(interval = 180)))),
    uiOutput("d1_pair_cards"),
    fluidRow(column(6, plotlyOutput("d1_map_spread", height = "360px")), column(6, plotlyOutput("d1_map_stay", height = "360px"))),
    plotlyOutput("d1_cumulative", height = "320px"),
    bridge("➜ 두 곡 모두 오래 남았지만 한 곡만 퍼졌습니다. 곡 전체로 넓혀, 첫 주부터 차례로 따져 봅니다."),

    hr(),
    h3("RQ 1 · 첫 주에 오래 머문 곡은 더 멀리 퍼질까?"),
    h4("왜 첫 7일로 나눴나"),
    plotlyOutput("d1w_spread", height = "330px"),
    d1_muted(sprintf("곡당 평균 들어간 나라 수: 첫날 %.2f곳 → 7일 %.2f곳 → 90일 %.2f곳. 첫 7일의 모습을 보고, 8–90일에 새 나라로 가는지를 따로 봅니다. (%s)",
                     sp[1], sp[2], sp[3], all_scope)),
    h4("첫 주에 1–3일 머문 곡과 4–7일 머문 곡"),
    fluidRow(column(6, plotlyOutput("d1w_group_mean", height = "380px")), column(6, plotlyOutput("d1w_group_any", height = "380px"))),
    d1_muted(sprintf("%s. 이 가운데 %.1f%%는 8–90일째에 새 나라가 한 곳도 없었습니다.", new_scope, 100 * W$zero_share)),
    h4("전체 곡으로 넓혀 보면: 90일 동안 오래 남은 곡은 더 많은 나라에 갔을까?"),
    plotlyOutput("d1w_recon", height = "360px"),
    d1_muted(sprintf("평균은 %.1f곳 → %.1f곳으로 늘지만, 한가운데 곡(중앙값)은 %g곳으로 같습니다. 일부 곡이 평균을 끌어올립니다. (%s)",
                     r$mean_markets[1], r$mean_markets[4], r$median_markets[4], all_scope)),
    bridge("➜ 첫 주에 오래 머문 곡이 새 나라에 더 갔고, 전체 곡으로 봐도 오래 남은 곡의 평균이 높습니다. 그런데 원래 잘될 곡이라 오래 머물고 퍼진 것은 아닐까요?"),

    hr(),
    h3("RQ 2 · 원래 잘될 곡이었거나, 이미 퍼진 곡이라서일까?"),
    h4("첫날 재생 수, 아티스트, 레이블이 비슷한 곡끼리 비교하면"),
    plotlyOutput("d1w_models", height = "340px"),
    d1_muted(sprintf("조건을 맞춰도 차이는 사라지지 않고 %+.3f곳에서 %+.3f곳이 됩니다. (신곡 %s곡 · 아티스트 %s명, 네 단계 모두 같은 곡)",
                     W$models$est[1], m4$est, fmt_int(W$n_same), fmt_int(W$n_artists))),
    h4("첫 주(2–7일)에 이미 다른 나라로 퍼진 곡을 빼면"),
    fluidRow(column(5, plotlyOutput("d1w_early", height = "380px")), column(7, plotlyOutput("d1w_quiet", height = "380px"))),
    d1_muted(sprintf("차이는 %+.3f곳에서 %+.3f곳으로 줄지만 0보다는 큽니다. 상당 부분은 첫 주에 이미 시작된 확산과 겹칩니다.", m4$est, q$est)),
    h4("함께 보기: 첫날 순위가 좋으면 오래 남을까, 멀리 퍼질까?"),
    d1_muted("첫날 순위만 다르고 다른 조건은 같은 곡끼리 비교한 것처럼 계산했습니다. 아래에서 맞출 조건을 하나씩 늘려 보세요. 대상은 전체 곡 중 33,938곡입니다."),
    radioButtons("d1_step", "어디까지 조건을 맞출까요?", setNames(names(D1_STEPS), unname(D1_STEPS)), selected = "D", inline = TRUE),
    fluidRow(column(6, plotlyOutput("d1_curve_stay", height = "380px")), column(6, plotlyOutput("d1_curve_spread", height = "380px"))),
    uiOutput("d1_step_note"),
    fluidRow(column(6, plotlyOutput("d1_ladder_stay", height = "300px")), column(6, plotlyOutput("d1_ladder_spread", height = "300px"))),
    tags$ul(
      tags$li(strong("왼쪽(남은 날): "), sprintf("어떤 조건을 맞춰도 첫날 약 40위 곡이 약 160위 곡보다 %.0f–%.0f일 더 남습니다.",
                                               min(D1$effects$effect[D1$effects$rq == "RQ2"]), max(D1$effects$effect[D1$effects$rq == "RQ2"]))),
      tags$li(strong("오른쪽(새 나라): "), sprintf("순위가 좋은 곡이 오히려 새 나라가 %.1f곳 적어 보입니다. 그런데 아티스트가 전에 들어갔던 나라 수까지 맞추면 차이가 %+.2f곳으로 거의 사라집니다.",
                                               abs(e3$effect), e3x$effect)),
      tags$li("가는 선(그럴듯한 범위)이 0을 넘나들면, 차이가 있다고 말하기 어렵다는 뜻입니다.")),
    bridge("➜ 첫 주에 머문 날의 차이는 조건을 맞춰도 남지만 작고, 이미 시작된 확산과 많이 겹칩니다. 그렇다면 맞히는 데에는 얼마나 도움이 될까요?"),

    hr(),
    h3("RQ 3 · 첫 주를 알면 퍼질 곡을 더 잘 맞힐까?"),
    d1_muted("정보를 더해 가며 '8–90일째에 새 나라에 들어갈지'를 맞혀 봤습니다. 같은 아티스트의 곡이 배우는 쪽과 확인하는 쪽에 함께 들어가지 않도록 나눴습니다."),
    fluidRow(column(7, plotlyOutput("d1w_auc", height = "360px")), column(5, plotlyOutput("d1w_gain", height = "360px"))),
    d1_muted(sprintf("신곡 %s곡 중 새 나라에 간 곡은 %s곡입니다. 첫 주에 머문 날 수만으로는 %s로 거의 맞히지 못하고, 첫날 정보에 더하면 조금 오릅니다.",
                     fmt_int(W$n_auc), fmt_int(W$events), d1_pct(au$auc[1]))),
    h4("전체 곡에서 뒤 시기 곡으로 확인해도"),
    plotlyOutput("d1_score_big", height = "330px"),
    d1_muted(sprintf("2017년 1–10월 곡 %s곡으로 규칙을 배우고, 그 뒤인 2018년 1–3월 곡 %s곡으로 확인했습니다. 위 그림과 곡 묶음·확인 방법이 달라 숫자를 직접 비교하지 않습니다.",
                     fmt_int(D1$split$n[D1$split$role == "train"]), fmt_int(D1$split$n[D1$split$role == "validation"]))),
    bridge("➜ 첫 주의 모습은 도움이 됩니다. 그럼 곡의 소리도 도움이 될까요?"),

    hr(),
    h3("4. 확산된 곡은 음향 특성이 다를까?"),
    d1_muted(sprintf("음향 분석 자료가 있는 %s곡만 봅니다 (2017–2018 차트 곡 %s곡 중 음향 자료가 붙은 %s곡에서, 90일을 지켜볼 수 있는 곡). 곡마다 소리 특징 %s개를 재서, 비슷한 소리끼리 가깝게 놓이도록 몇 개의 축으로 줄였습니다.",
                     fmt_int(D1$audio_counts$n), fmt_int(D1$audio_counts$chart_tracks), fmt_int(D1$audio_counts$matched), fmt_int(D1$audio_counts$raw_features))),
    fluidRow(column(4, selectInput("d1_ax_x", "가로축", d1_pc_choices, "PC1")),
             column(4, selectInput("d1_ax_y", "세로축", d1_pc_choices, "PC2")),
             column(4, checkboxInput("d1_audio_single", "첫 주에 한 나라 차트에만 있던 곡만 보기", FALSE))),
    h4("PCA 분석 및 해석"),
    d1_muted(sprintf("분석 %s곡 · 원본 1,024개 변수 중 전처리 후 %s개 사용 · 90%% 누적 설명 분산까지 PC %s개 (%.1f%%).",
      fmt_int(nrow(audio$songs)), fmt_int(nrow(audio$loadings)), audio_k, 100 * audio$variance$cumulative[audio_k])),
    plotlyOutput("di_variance", height = "350px"),
    selectInput("di_pc", "주성분 선택", choices = audio_pc, selected = "PC1"),
    radioButtons("d1_loading_view", "Loading 보기", c("범주별" = "family", "개별 변수 Top 10" = "top"), inline = TRUE),
    conditionalPanel("input.d1_loading_view == 'family'", plotlyOutput("di_loading_family", height = "350px")),
    conditionalPanel("input.d1_loading_view == 'top'", plotlyOutput("di_loading_top", height = "470px")),
    tags$details(tags$summary("전체 변수 loading 검색"), textInput("di_loading_search", "변수명 검색"), tableOutput("di_loading_detail")),
    d1_muted("주파수 대역별 평균·변동을 따로 기록해 관련 변수가 많습니다. 제곱 loading 비중이 변수 개수 비중보다 크면 해당 PC를 구성하는 비중이 상대적으로 큰 것입니다."),
    h4("확산곡과 미확산곡 비교"),
    fluidRow(column(7, plotlyOutput("d1_sound_map", height = "460px")), column(5, selectInput("d1_ax_x", "가로축", d1_pc_choices, "PC1"), selectInput("d1_ax_y", "세로축", d1_pc_choices, "PC2"), checkboxInput("d1_audio_single", "첫 주 1개국 출발 곡", FALSE))),
    d1_muted(sprintf("두 축이 담는 것은 소리 차이의 %.0f%%뿐입니다. 소리는 한두 가지로 요약되지 않아, 축을 바꿔 가며 확인할 수 있게 했습니다. 여기서 '퍼진 곡'은 8–90일 사이에 새 나라에 한 곳이라도 들어간 곡입니다.",
                     100 * D1$variance$cumulative[2])),
    bridge("전체 음향 패턴에서는 확산곡의 뚜렷한 공통점을 발견하지 못했습니다. 그렇다면 개별 음향 특성은 음악의 인기와 국가 간 확산에 어떤 관계를 가질까요?"),
    h3("5. 어떤 음향 특성이 음악의 인기와 확산에 관련될까?"),
    h4("글로벌 인기와 음향 특성"), plotlyOutput("di_global_forest", height = "480px"),
    plotlyOutput("di_global_onset", height = "340px"),
    h4("국가 확산과 음향 특성"),
    fluidRow(column(4, selectInput("di_sample", "분석 표본", c("전체 곡", "첫 주 1개국 차트 곡"))), column(4, selectInput("di_outcome", "결과", c("진입곡의 추가 국가 수", "새 국가 진입 여부"), selected = "진입곡의 추가 국가 수")), column(4, selectInput("di_stage", "보정 수준", c("배경 보정", "첫 주 반응 추가"), selected = "첫 주 반응 추가"))),
    uiOutput("di_expansion_n"), plotlyOutput("di_expansion_forest", height = "480px"), uiOutput("di_expansion_result"),
    h4("예측 성능"), plotlyOutput("d1_score_audio", height = "300px"), plotlyOutput("di_cv", height = "350px"), uiOutput("di_cv_result"),
    h4("소리를 더하면 더 잘 맞힐까?"),
    checkboxInput("d1_score_single", "첫 주에 한 나라 차트에만 있던 곡만 보기", FALSE),
    plotlyOutput("d1_score_audio", height = "300px"),
    d1_muted("다섯 번 나눠 확인한 평균입니다. 소리를 더해도 맞히는 비율은 오르지 않고, 소리 특징을 모두 넣으면 오히려 떨어집니다."),
    bridge("➜ 퍼질 곡을 알려준 것은 소리가 아니라 첫 주에 실제로 일어난 일이었습니다. 그럼 곡은 어느 나라로 건너갈까요?"),

    hr(),
    h3("곡은 어느 나라로 건너갔을까? → Data 2로"),
    d1_muted("한 나라에서 시작해 몇 주에 걸쳐 퍼진 곡을 고르면, 출발 나라에서 새로 들어간 나라로 선을 긋습니다. 선 색은 Data 2와 같습니다: 주황 = 출발 나라와 같은 말, 파랑 = 다른 말."),
    fluidRow(column(8, selectInput("d1_bridge_song", "곡 고르기", d1_bridge_choices, width = "100%")),
             column(4, uiOutput("d1_bridge_cards"))),
    plotlyOutput("d1_bridge_map", height = "460px"),
    d1_muted("선은 단순하게 출발 나라에서 그었습니다. 실제로는 중간에 들른 나라를 거쳐 건너갔을 수도 있습니다. 전 세계 동시 발매곡은 시차 때문에 한 나라에서 먼저 시작한 것처럼 보여 목록에서 뺐습니다."),
    div(class = "alert alert-success", style = "margin-top: 10px;",
        strong("➜ Data 2: "), "곡 하나로는 우연일 수 있습니다. 모든 곡과 모든 나라쌍으로 넓혀, 노래가 사람이 많이 오가는 길과 같은 말을 쓰는 길로 더 많이 건너갔는지 Data 2 탭에서 따져 봅니다."),

    hr(),
    tags$details(tags$summary(strong("자료와 한계")), tags$ul(
      tags$li(sprintf("신곡 분석: 발매 1일 전–30일 후에 한 나라 차트에 처음 오른 2017–2018년 발매곡. 처음 오른 날은 %s ~ %s입니다.", W$period[1], W$period[2])),
      tags$li("2017–2018년 Spotify 나라별 일간 차트(59개 나라, Global 차트는 나라 수에서 뺌). 곡은 Spotify 곡 번호로 구분했고, 처음 차트에 오른 날부터 90일을 모두 볼 수 있는 곡만 썼습니다."),
      tags$li("나라마다 차트를 기록하기 시작한 날이 달라, 기록이 없는 날을 '차트에 없었던 날'로 세지 않았습니다."),
      tags$li("같은 곡이 리믹스·재발매로 다른 곡 번호를 가진 경우는 따로 셉니다."),
      tags$li("RQ 2·3과 첫날 순위의 결과는 함께 나타나는 경향이며, 원인과 결과를 증명하지 않습니다."),
      tags$li(sprintf("음향 분석은 음향 자료가 붙은 곡(차트 곡의 %.0f%%)만 봅니다. 유명한 곡에 음향 자료가 더 많이 있을 수 있어 전체 곡으로 넓혀 말할 수 없습니다.",
                      100 * D1$audio_counts$matched / D1$audio_counts$chart_tracks)))),
    tags$details(tags$summary(strong("통계를 아는 사람용: 자세한 숫자와 방법")),
      tags$ul(
        tags$li("RQ 1·2 신곡 분석: 8–90일 신규 진입 국가 수를 첫 7일 중 최초 시장 차트 등장일 수에 회귀(OLS). 보정 log(첫날 스트리밍)+최초 시장 고정효과 → log(1+직전 90일 곡 수) → 레이블 고정효과. 95% 구간은 아티스트 군집."),
        tags$li("RQ 3 신곡 분석: 릿지 로지스틱, 아티스트 단위 5겹 교차검증 ROC-AUC. 구간은 아티스트 부트스트랩 1,000회."),
        tags$li("첫날 순위: 첫날 상대 순위(0 = 1위)의 0.8→0.2 대조. 남은 날 = 2–90일 고유 등장일(89일 상한을 반영한 모형), 새 나라 = 첫날 뒤 추가 진입 국가 수(진입 여부와 규모의 2단계 결합 기대값). 단계 B(초기 인기·확산) → C(+아티스트·레이블 사전 곡 수) → D(+최초 시장·연월·요일) → E(D + 아티스트 사전 진출 국가·레이블 사전 스트리밍). 95% 구간은 첫 표기 아티스트×최초 시장 집합 이중 군집."),
        tags$li("RQ 3 전체 곡: 릿지 로지스틱, 학습 2017-01-02~10-03, 시간 간격(purge) 뒤 검증 2018-01-01~04-02의 ROC-AUC. 테스트 집단은 쓰지 않음."),
        tags$li("소리를 더한 예측: 아티스트 분리 5겹 교차검증 ROC-AUC. A=연도·최초 시장, B=A+첫 주 차트 반응, C=B+대표 음향 11개, D=B+학습 자료에서 계산한 전체 음향 PCA."),
        tags$li("소리 지도: Essentia 음향 특징 830개 표준화 PCA. 막대는 선택한 가로축 점수의 5분위별 8–90일 신규 국가 진입 비율.")),
      tableOutput("d1_stats_table"))
  )
}

# ---- 서버 ------------------------------------------------------------------------
data1_server <- function(input, output, session) {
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
  output$d1w_group_any <- renderPlotly({
    g <- W$groups
    d1_columns(g$group, 100 * g$any_new, sprintf("%.1f%%", 100 * g$any_new), D1_WEEK_COLORS,
               "8–90일째 새 나라에 간 곡의 비율", d1w_days, "곡 비율 (%)")
  })
  output$d1w_recon <- renderPlotly({
    r <- W$recon
    x <- factor(paste0(c("1–7", "8–30", "31–60", "61–90"), "일"), levels = paste0(c("1–7", "8–30", "31–60", "61–90"), "일"))
    plot_ly(x = x, y = r$mean_markets, type = "bar", name = "평균", marker = list(color = D1_SPREAD),
            text = sprintf("%.1f", r$mean_markets), textposition = "outside", cliponaxis = FALSE,
            hovertext = sprintf("%s: 평균 %.1f곳 (%s곡)", x, r$mean_markets, fmt_int(r$tracks)), hoverinfo = "text") %>%
      add_trace(y = r$median_markets, name = "한가운데 곡 (중앙값)", marker = list(color = "#A9CDCD"),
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
                  sprintf("신곡: 퍼질 곡을 맞히는 비율 (n=%s곡)", fmt_int(W$n_auc)))
  })
  output$d1w_gain <- renderPlotly({
    z <- W$gain
    d1_range(c("첫날 정보에 더할 때", "2–7일 확산까지 알 때"), 100 * z$diff, 100 * z$lo, 100 * z$hi, "%+.1f",
             "첫 주 머문 날을 더해 오른 폭", "맞히는 비율의 상승 (%p)")
  })

  # 도입: 두 곡 비교
  d1_pair <- reactive({ req(input$d1_pair); D1$pairs[as.integer(input$d1_pair), ] })
  d1_upto <- reactive(if (is.null(input$d1_day)) 89 else input$d1_day)
  output$d1_pair_cards <- renderUI({
    pr <- d1_pair()
    fluidRow(d1_song_card(pr$spread, D1_SPREAD, "멀리 퍼진 곡"), d1_song_card(pr$stay, D1_STAY, "오래 남았지만 퍼지지 않은 곡"))
  })
  output$d1_map_spread <- renderPlotly(d1_song_map(d1_pair()$spread, d1_upto(), D1_SPREAD))
  output$d1_map_stay <- renderPlotly(d1_song_map(d1_pair()$stay, d1_upto(), D1_STAY))
  output$d1_cumulative <- renderPlotly(d1_cumulative(c(d1_pair()$spread, d1_pair()$stay), c(D1_SPREAD, D1_STAY), d1_upto()))

  # RQ 2 함께 보기: 첫날 순위 → 남은 날 / 새 나라
  d1_stage <- reactive({ st <- if (is.null(input$d1_step)) "D" else input$d1_step; if (st == "E") "D" else st })
  output$d1_curve_stay <- renderPlotly(d1_curve("RQ2", d1_stage(), D1_STAY, "첫날 뒤 차트에 남은 날 (예상)",
                                                "첫날 순위에 따른 남은 날 (n=33,938곡)"))
  output$d1_curve_spread <- renderPlotly(d1_curve("RQ3", d1_stage(), D1_SPREAD, "새로 들어간 나라 수 (예상)",
                                                  "첫날 순위에 따른 새 나라 수 (n=33,938곡)") %>% layout(yaxis = list(range = c(0, 1.5))))
  output$d1_step_note <- renderUI({
    if (!identical(input$d1_step, "E")) return(NULL)
    div(class = "alert alert-warning", "마지막 단계는 곡선 대신 아래 막대의 차이만 계산해 두었습니다. 위 곡선은 바로 앞 단계(+ 출발 나라·시기)입니다.")
  })
  output$d1_ladder_stay <- renderPlotly(d1_ladder("RQ2", input$d1_step, "일", "단계별 차이: 남은 날 (청록 = 지금)"))
  output$d1_ladder_spread <- renderPlotly(d1_ladder("RQ3", input$d1_step, "곳", "단계별 차이: 새 나라 (청록 = 지금)"))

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
  d1_sound_groups <- reactive({
    a <- d1_audio(); req(input$d1_ax_x)
    v <- a[[input$d1_ax_x]]
    g <- cut(rank(v, ties.method = "first"), 5, labels = c("가장 왼쪽", "왼쪽", "가운데", "오른쪽", "가장 오른쪽"))
    out <- data.frame(group = levels(g), n = as.vector(table(g)), rate = as.vector(tapply(a$expanded, g, mean)))
    # 다섯 구역의 비율 차이가 우연으로 생길 만한 크기인지 (카이제곱 검정; 화면에는 쉬운 말로만 표시)
    attr(out, "p") <- suppressWarnings(stats::chisq.test(table(g, a$expanded))$p.value)
    out
  })
  output$d1_sound_bars <- renderPlotly({
    d <- d1_sound_groups(); overall <- mean(d1_audio()$expanded)
    plot_ly(x = factor(d$group, levels = d$group), y = 100 * d$rate, type = "bar", marker = list(color = D1_SPREAD),
            text = sprintf("%.0f%%", 100 * d$rate), textposition = "outside", cliponaxis = FALSE,
            hovertext = sprintf("%s 구역 %s곡 중 %.0f%%가 퍼짐", d$group, fmt_int(d$n), 100 * d$rate), hoverinfo = "text") %>%
      layout(title = sprintf("가로축을 다섯 구역으로 나눴을 때<br>퍼진 곡 비율 (n=%s곡)", fmt_int(sum(d$n))), margin = list(t = 70),
             xaxis = list(title = "소리 지도의 가로 위치"), yaxis = list(title = "퍼진 곡 비율 (%)", range = c(0, 45)),
             shapes = list(dotted_hline(100 * overall)),
             annotations = list(list(x = 1, xref = "paper", y = 100 * overall, yref = "y", yanchor = "bottom", xanchor = "right",
                                     text = sprintf("전체 평균 %.0f%%", 100 * overall), showarrow = FALSE, font = list(color = "#666"))))
  })
  output$d1_sound_text <- renderUI({
    d <- d1_sound_groups()
    p(sprintf("지금 고른 가로축에서 구역별 퍼진 곡 비율은 %.0f%%–%.0f%%입니다. 구역마다 곡이 약 %s곡이라 이 정도 차이는 ",
              100 * min(d$rate), 100 * max(d$rate), fmt_int(round(mean(d$n)))),
      strong(plain_chance(attr(d, "p"))), "입니다. 다른 축으로 바꿔 봐도 마찬가지입니다.")
  })

  # 맞히기 (전체 곡, 음향)
  output$d1_score_big <- renderPlotly({
    d1_score_bars(c("첫날에 알 수 있는 정보", "+ 첫 주에 차트에 있던 날 수", "+ 첫 주에 새로 들어간 나라 수", "+ 첫 주 정보 둘 다"),
                  D1$predict_big$score, c(D1_GRAY, D1_SPREAD, D1_SPREAD, D1_SPREAD),
                  sprintf("전체 곡: 2018년 초 곡으로 확인 (n=%s곡)", fmt_int(D1$split$n[D1$split$role == "validation"])))
  })
  output$d1_score_audio <- renderPlotly({
    x <- if (isTRUE(input$d1_score_single)) D1$audio_cv_single else D1$audio_cv
    d1_score_bars(c("기본 정보 (연도·첫 나라)", "+ 첫 주 차트 반응", "+ 대표 소리 특징 11개", "+ 소리 특징 전체"),
                  x$roc_auc, c(D1_GRAY, D1_SPREAD, D1_SOUND, D1_SOUND),
                  sprintf("음향 자료가 있는 곡 (n=%s곡)", fmt_int(x$n[1])))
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
    fig <- plot_ly()
    done <- c(FALSE, FALSE)
    for (i in seq_len(nrow(l))) {
      k <- if (is.na(l$shared[i])) 1 else l$shared[i] + 1
      fig <- add_geo_route(fig, b$origin, l$country[i], LANG_COLORS[k], 1.8, 0.7,
                           sprintf("%s → %s<br>%d일째에 처음 오름<br>%s<br>두 나라 사이 이주한 사람(추정, 연평균): %s명",
                                   ko(b$origin), ko(l$country[i]), l$lag_day[i], LANG_NAMES[k],
                                   ifelse(is.na(l$migration[i]), "자료 없음", fmt_int(l$migration[i]))),
                           name = if (done[k]) NULL else LANG_NAMES[k])
      done[k] <- TRUE
    }
    fig %>%
      add_trace(type = "scattergeo", mode = "markers", locations = unname(iso3_of[b$origin]), locationmode = "ISO-3",
                marker = list(size = 15, color = "#222", symbol = "star"), text = paste(ko(b$origin), "· 첫날"), hoverinfo = "text", showlegend = FALSE) %>%
      layout(title = sprintf("%s · %s: %s에서 출발해 90일 안에 새로 들어간 나라 %d곳 (n=1곡)", s$title, s$artist, ko(b$origin), nrow(l)),
             geo = GEO_LAYOUT, margin = list(l = 0, r = 0, t = 45, b = 0), legend = list(orientation = "h", y = -0.02, x = 0))
  })

  output$d1_stats_table <- renderTable({
    e <- D1$effects
    data.frame(결과 = ifelse(e$rq == "RQ2", "남은 날(일)", "새 나라(곳)"), 단계 = unname(D1_STEPS[e$step]),
               차이 = sprintf("%+.3f", e$effect), `95% 구간` = sprintf("%+.3f ~ %+.3f", e$ci_low, e$ci_high), n = e$n, check.names = FALSE)
  }, striped = TRUE, spacing = "xs")
}
