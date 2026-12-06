"""Data 1 · 오래 남는 곡과 멀리 퍼지는 곡은 다를까? (R Shiny data1_story.R과 같은 6장면)

app.py에서  render_data1(load_language_data(), ko)  를 Data 1 탭 안에서 부르면 된다.
모형을 새로 적합하지 않는다. 저장된 분석 결과를 data1/ 폴더의 CSV/JSON으로 읽는다
(만드는 코드: 지원/P3/scripts/build_team_data1.R). 화면 문구는 통계 용어 없이 쓴다.
"""
import json
import math
from pathlib import Path

import numpy as np
import pandas as pd
import plotly.graph_objects as go
import streamlit as st

DATA_DIR = Path(__file__).resolve().parent / "data1"

SPREAD = "#008080"   # 청록 = 멀리 퍼진 곡
STAY = "#C0702A"     # 갈색 = 오래 남았지만 퍼지지 않은 곡
GRAY = "#AEB8BC"
SOUND = "#7A6FB0"
NEW_COLORS = ["#D3DADD", "#7DB8B8", "#008080"]
NEW_LABELS = ["새 나라 0곳", "새 나라 1–2곳", "새 나라 3곳 이상"]
STAY_BINS = [-1, 0, 6, 29, 59, 89]
STAY_LABELS = ["0일", "1–6일", "7–29일", "30–59일", "60–89일"]
STEPS = {"B": "첫날 재생 수·나라 수를 맞춤", "C": "+ 아티스트·레이블이 전에 차트에 올린 곡 수",
         "D": "+ 출발 나라·시기", "E": "+ 아티스트가 전에 들어갔던 나라 수"}
RANK_TICKS = dict(tickvals=[0.05, 0.2, 0.5, 0.8, 0.95],
                  ticktext=["최상위<br>(약 10위)", "약 40위", "약 100위", "약 160위", "최하위<br>(약 190위)"])
LANG_COLORS = {0: "#5B7DB1", 1: "#D9822B"}
LANG_NAMES = {0: "다른 말", 1: "같은 말"}
GEO_LAYOUT = dict(showland=True, landcolor="#F1F3F5", showcountries=True, countrycolor="#D0D4D9", projection_type="natural earth")


def pct(x):
    return f"{100 * x:.0f}%"


def fmt_int(x):
    return f"{int(round(x)):,}"


def plain_chance(p):
    return "우연으로 보기 어려움" if p < 0.05 else "우연일 수도 있음"


@st.cache_data(show_spinner="Data 1 결과를 불러오는 중입니다...")
def load_data1():
    r = lambda name: pd.read_csv(DATA_DIR / name)
    meta = json.loads((DATA_DIR / "meta.json").read_text(encoding="utf-8"))
    return {"songs": r("songs.csv.gz"), "pairs": r("pairs.csv"), "entries": r("entries.csv"), "curves": r("curves.csv"),
            "effects": r("effects.csv"), "predict_big": r("predict_big.csv"), "split": r("split.csv").set_index("role")["n"],
            "audio": r("audio.csv.gz"), "variance": r("variance.csv"), "audio_cv": r("audio_cv.csv"),
            "audio_cv_single": r("audio_cv_single.csv"), "meta": meta}


def data1_ready():
    return (DATA_DIR / "meta.json").exists()


def chisq_p_df4(table):
    """5구역 × (퍼짐/안 퍼짐) 표의 카이제곱 검정 p값. 자유도 4이면 p = e^(-x/2)(1 + x/2)."""
    t = np.asarray(table, dtype=float)
    expected = t.sum(1, keepdims=True) * t.sum(0, keepdims=True) / t.sum()
    x = float(((t - expected) ** 2 / expected).sum())
    return math.exp(-x / 2) * (1 + x / 2)


# ---- 그림 함수 -------------------------------------------------------------------------
def song_map(d, song, upto, color, iso, ko):
    e = d["entries"].loc[d["entries"]["song_id"].eq(song["id"]) & d["entries"]["lag_day"].le(upto)].sort_values("lag_day")
    origin, later = e.loc[e["lag_day"].eq(0)], e.loc[e["lag_day"].gt(0)]
    fig = go.Figure()
    fig.add_trace(go.Scattergeo(locations=[iso.get(c) for c in later["country"]], locationmode="ISO-3", mode="markers",
                                marker=dict(size=9, color=color, opacity=0.85, line=dict(color="white", width=1)),
                                text=[f"{ko(c)} · {l}일째에 처음 오름" for c, l in zip(later["country"], later["lag_day"])],
                                hoverinfo="text", showlegend=False))
    fig.add_trace(go.Scattergeo(locations=[iso.get(c) for c in origin["country"]], locationmode="ISO-3", mode="markers",
                                marker=dict(size=15, color="#222", symbol="star"), text=[f"{ko(c)} · 첫날" for c in origin["country"]],
                                hoverinfo="text", showlegend=False))
    fig.update_layout(title=dict(text=f"<b>{song['title']}</b> · {song['artist']}<br><sup>{upto}일째까지 새로 들어간 나라 {len(later)}곳 (★ = 첫날 나라)</sup>",
                                 font=dict(size=15)), height=360, margin=dict(l=0, r=0, t=60, b=0), geo=GEO_LAYOUT)
    return fig


def cumulative(d, songs, colors, upto):
    fig = go.Figure()
    for song, color in zip(songs, colors):
        lags = d["entries"].loc[d["entries"]["song_id"].eq(song["id"]), "lag_day"].to_numpy()
        y = [int((lags <= day).sum()) for day in range(90)]
        fig.add_trace(go.Scatter(x=list(range(90)), y=y, mode="lines", line=dict(color=color, width=3), name=song["title"],
                                 text=[f"{song['title']}<br>{day}일째: {v}개 나라" for day, v in enumerate(y)], hoverinfo="text"))
        fig.add_annotation(x=89, y=y[-1], text=f"<b>{song['title']}</b> {y[-1]}개국", showarrow=False, xanchor="right", yanchor="bottom")
    fig.add_vline(x=upto, line_dash="dot", line_color="#888")
    fig.update_layout(title="들어간 나라 수가 날마다 어떻게 늘었나 (두 곡)", height=320, margin=dict(t=50), showlegend=False,
                      xaxis=dict(title="처음 차트에 오른 뒤 며칠째", range=[0, 90]), yaxis=dict(title="차트에 오른 나라 수 (누적)", rangemode="tozero"))
    return fig


def curve(d, rq, stage, color, ytitle, title, yrange=None):
    z = d["curves"].loc[d["curves"]["rq"].eq(rq) & d["curves"]["stage"].eq(stage)].sort_values("value")
    rgb = tuple(int(color[i:i + 2], 16) for i in (1, 3, 5))
    fig = go.Figure()
    fig.add_trace(go.Scatter(x=z["value"].tolist() + z["value"][::-1].tolist(), y=z["ci_high"].tolist() + z["ci_low"][::-1].tolist(),
                             fill="toself", fillcolor=f"rgba({rgb[0]},{rgb[1]},{rgb[2]},0.18)", line=dict(width=0), hoverinfo="skip", showlegend=False))
    fig.add_trace(go.Scatter(x=z["value"].tolist(), y=z["estimate"].tolist(), mode="lines", line=dict(color=color, width=3), showlegend=False,
                             text=[f"첫날 차트 위치: 위에서 {100 * v:.0f}%<br>{ytitle}: {e:.1f}" for v, e in zip(z["value"], z["estimate"])], hoverinfo="text"))
    fig.update_layout(title=title, height=380, margin=dict(t=60), xaxis=dict(title="첫날 순위 (왼쪽일수록 좋음)", **RANK_TICKS),
                      yaxis=dict(title=ytitle, rangemode="tozero", range=yrange))
    return fig


def ladder(d, rq, current, unit, title):
    e = d["effects"].loc[d["effects"]["rq"].eq(rq)].set_index("step").loc[list(STEPS)]
    labels = [f"{STEPS[s]}  <b>{v:+.1f}{unit}</b>" for s, v in zip(e.index, e["effect"])]
    fig = go.Figure(go.Bar(y=labels, x=e["effect"].tolist(), orientation="h", marker_color=[SPREAD if s == current else "#C9CED6" for s in e.index],
                           error_x=dict(type="data", symmetric=False, array=(e["ci_high"] - e["effect"]).tolist(), arrayminus=(e["effect"] - e["ci_low"]).tolist(), color="#555"),
                           hovertext=[f"{STEPS[s]}<br>차이 {v:+.2f}{unit} (그럴듯한 범위 {lo:+.2f} ~ {hi:+.2f})"
                                      for s, v, lo, hi in zip(e.index, e["effect"], e["ci_low"], e["ci_high"])], hoverinfo="text"))
    fig.update_layout(title=title, height=300, margin=dict(t=60, l=10), yaxis=dict(autorange="reversed", automargin=True),
                      xaxis=dict(title=f"약 40위 곡 − 약 160위 곡 ({unit})", zeroline=True, zerolinewidth=2))
    return fig


def score_bars(labels, scores, colors, title):
    fig = go.Figure(go.Bar(y=labels, x=[100 * s - 50 for s in scores], base=50, orientation="h", marker_color=colors,
                           text=[f"{100 * s:.0f}%" for s in scores], textposition="outside", cliponaxis=False,
                           hovertext=[f"{l}<br>맞히는 비율 {100 * s:.1f}%" for l, s in zip(labels, scores)], hoverinfo="text"))
    fig.update_layout(title=title, height=320, margin=dict(t=60, l=10), yaxis=dict(autorange="reversed", automargin=True),
                      xaxis=dict(title="퍼질 곡을 맞히는 비율 (50% = 동전 던지기)", range=[50, 100]))
    return fig


def song_card(container, song, color, tag, ko):
    container.markdown(
        f"<div style='border-left:6px solid {color};padding:8px 14px;background:#F8FAFA;border-radius:6px'>"
        f"<h5>{tag}</h5><p><b>{song['title']}</b> · {song['artist']}</p>"
        f"<p>첫날: {ko(song['first_country'])} 차트 {int(song['first_rank'])}위 ({ko(song['first_country'])} 한 곳)</p>"
        f"<p>그 뒤 89일 중 차트에 있던 날: {int(song['days_after'])}일</p>"
        f"<p><b>새로 들어간 나라: {int(song['new_after'])}곳</b></p></div>", unsafe_allow_html=True)


def bridge(text):
    st.success("➜ " + text)


# ---- 화면 ------------------------------------------------------------------------------
def render_pair_comparison(lang, ko):
    """Descriptive pair example, rendered only at the end of longevity EDA."""
    d=load_data1()
    by_id=d['songs'].set_index('id')
    song=lambda i: {**by_id.loc[i].to_dict(),'id':i}
    iso=lang['iso']
    st.markdown('#### 비슷하게 시작한 두 곡, 90일 뒤엔?')
    st.caption("두 곡 모두 첫날 미국 차트 한 곳에서, 160위 아래로 시작했습니다. 그리고 둘 다 90일 거의 내내 차트에 남았습니다. 슬라이더를 움직이면 날짜가 흐릅니다.")
    a, b = st.columns(2)
    pair_i = a.selectbox("두 곡 고르기", range(len(d["pairs"])), format_func=lambda i: d["pairs"]["label"].iloc[i], key="d1_pair")
    upto = b.slider("처음 차트에 오른 뒤 며칠째까지 볼까요?", 0, 89, 89, key="d1_day")
    pr = d["pairs"].iloc[pair_i]
    s_spread, s_stay = song(int(pr["spread"])), song(int(pr["stay"]))
    a, b = st.columns(2)
    song_card(a, s_spread, SPREAD, "멀리 퍼진 곡", ko)
    song_card(b, s_stay, STAY, "오래 남았지만 퍼지지 않은 곡", ko)
    a, b = st.columns(2)
    a.plotly_chart(song_map(d, s_spread, upto, SPREAD, iso, ko), width="stretch")
    b.plotly_chart(song_map(d, s_stay, upto, STAY, iso, ko), width="stretch")
    st.plotly_chart(cumulative(d, [s_spread, s_stay], [SPREAD, STAY], upto), width="stretch")

    st.caption("두 곡은 전체 곡 자료에서 선택한 사례입니다. 대표 표본이나 원인의 증거가 아니며, 다음 신곡 RQ 분석과 표본이 다릅니다.")


def render_data1(lang, ko):
    """lang = app.py의 load_language_data() 결과 (pairs, iso 사용), ko = 나라 코드 → 한글 이름 함수."""
    if not data1_ready():
        st.warning("Data 1 결과 폴더(data1/)를 찾을 수 없습니다.")
        return
    d = load_data1()
    songs, meta, iso = d["songs"], d["meta"], lang["iso"]
    pb = d["predict_big"]["score"]

    # ④ 소리 지도
    st.divider()
    st.markdown("#### ④ 퍼진 곡은 소리가 다를까?")
    ac = meta["audio_counts"]
    st.caption(f"음향 분석 자료가 있는 {ac['n']:,}곡만 봅니다 (2017–2018 차트 곡 {ac['chart_tracks']:,}곡 중 음향 자료가 붙은 {ac['matched']:,}곡에서, 90일을 지켜볼 수 있는 곡). "
               f"곡마다 소리 특징 {ac['raw_features']:,}개를 재서, 비슷한 소리끼리 가깝게 놓이도록 몇 개의 축으로 줄였습니다.")
    cum = d["variance"]["cumulative"].to_numpy()
    shares = np.diff(np.r_[0, cum[:5]])
    pc_name = {f"PC{i + 1}": f"소리 축 {i + 1} (소리 차이의 {100 * shares[i]:.0f}%)" for i in range(5)}
    a, b, c = st.columns(3)
    ax_x = a.selectbox("가로축", list(pc_name), 0, format_func=pc_name.get, key="d1_ax_x")
    ax_y = b.selectbox("세로축", list(pc_name), 1, format_func=pc_name.get, key="d1_ax_y")
    single = c.checkbox("첫 주에 한 나라 차트에만 있던 곡만 보기", key="d1_audio_single")
    au = d["audio"].loc[d["audio"]["one_country"]] if single else d["audio"]
    span = lambda v: (lambda q: [q[0] - 0.08 * (q[1] - q[0]), q[1] + 0.08 * (q[1] - q[0])])(np.quantile(v, [0.005, 0.995]))
    rx, ry = span(au[ax_x]), span(au[ax_y])
    hidden = int((~au[ax_x].between(*rx) | ~au[ax_y].between(*ry)).sum())
    fig = go.Figure()
    for flag, name, color, op in [(0, "퍼지지 않은 곡", GRAY, 0.45), (1, "퍼진 곡", SPREAD, 0.9)]:
        g = au.loc[au["expanded"].eq(flag)]
        fig.add_trace(go.Scatter(x=g[ax_x].tolist(), y=g[ax_y].tolist(), mode="markers", name=f"{name} ({len(g):,}곡)",
                                 marker=dict(size=7, color=color, opacity=op, line=dict(color="white", width=0.5)),
                                 text=[f"{t} · {ar}<br>8–90일 새 나라 {n}곳" for t, ar, n in zip(g["title"], g["artist"], g["new_after"])], hoverinfo="text"))
    fig.add_annotation(x=1, y=1, xref="paper", yref="paper", xanchor="right", showarrow=False, text=f"소리가 아주 특이한 {hidden}곡은 그림 밖", font=dict(color="#666", size=11))
    fig.update_layout(title=f"소리 지도: 가까운 점일수록 소리가 비슷함 (n={len(au):,}곡)", height=460, margin=dict(t=50, b=100),
                      xaxis=dict(title=pc_name[ax_x], zeroline=False, range=rx), yaxis=dict(title=pc_name[ax_y], zeroline=False, range=ry),
                      legend=dict(orientation="h", y=-0.2, x=0))
    zone = pd.qcut(au[ax_x].rank(method="first"), 5, labels=["가장 왼쪽", "왼쪽", "가운데", "오른쪽", "가장 오른쪽"])
    grp = au.groupby(zone, observed=False)["expanded"].agg(["mean", "size"])
    p = chisq_p_df4(pd.crosstab(zone, au["expanded"]))
    overall = au["expanded"].mean()
    bars = go.Figure(go.Bar(x=list(grp.index), y=(100 * grp["mean"]).tolist(), marker_color=SPREAD, text=[f"{100 * v:.0f}%" for v in grp["mean"]],
                            textposition="outside", cliponaxis=False,
                            hovertext=[f"{z} 구역 {n:,}곡 중 {100 * v:.0f}%가 퍼짐" for z, v, n in zip(grp.index, grp["mean"], grp["size"])], hoverinfo="text"))
    bars.add_hline(y=100 * overall, line_dash="dot", line_color="#888", annotation_text=f"전체 평균 {100 * overall:.0f}%", annotation_position="top right")
    bars.update_layout(title=f"가로축을 다섯 구역으로 나눴을 때<br>퍼진 곡 비율 (n={len(au):,}곡)", height=460, margin=dict(t=70),
                       xaxis=dict(title="소리 지도의 가로 위치"), yaxis=dict(title="퍼진 곡 비율 (%)", range=[0, 45]))
    a, b = st.columns([7, 5])
    a.plotly_chart(fig, width="stretch")
    b.plotly_chart(bars, width="stretch")
    st.caption(f"두 축이 담는 것은 소리 차이의 {100 * cum[1]:.0f}%뿐입니다. 소리는 한두 가지로 요약되지 않아, 축을 바꿔 가며 확인할 수 있게 했습니다. "
               "여기서 '퍼진 곡'은 8–90일 사이에 새 나라에 한 곳이라도 들어간 곡입니다.")
    st.markdown(f"지금 고른 가로축에서 구역별 퍼진 곡 비율은 {100 * grp['mean'].min():.0f}%–{100 * grp['mean'].max():.0f}%입니다. "
                f"구역마다 곡이 약 {grp['size'].mean():.0f}곡이라 이 정도 차이는 **{plain_chance(p)}**입니다. 다른 축으로 바꿔 봐도 마찬가지입니다.")
    bridge("어느 축으로 봐도 퍼진 곡이 따로 모여 있지 않습니다. 그렇다면 무엇을 알면 퍼질 곡을 맞힐 수 있을까요?")

    # ⑤ 맞히기
    st.divider()
    st.markdown("#### ⑤ 무엇을 알면 퍼질 곡을 맞힐까?")
    st.caption("정보를 하나씩 더해 가며 '8–90일 사이에 새 나라에 들어갈지'를 맞혀 봤습니다. 두 그림은 곡 묶음과 확인 방법이 달라, 서로의 숫자를 직접 비교하지 않습니다.")
    a, b = st.columns(2)
    with a:
        st.plotly_chart(score_bars(["첫날에 알 수 있는 정보", "+ 첫 주에 차트에 있던 날 수", "+ 첫 주에 새로 들어간 나라 수", "+ 첫 주 정보 둘 다"],
                                   list(pb), [GRAY, SPREAD, SPREAD, SPREAD], f"전체 곡: 2018년 초 곡으로 확인 (n={d['split']['validation']:,}곡)"), width="stretch")
        st.caption(f"2017년 1–10월 곡 {d['split']['train']:,}곡으로 규칙을 배우고, 그 뒤인 2018년 1–3월 곡 {d['split']['validation']:,}곡으로 확인했습니다.")
    with b:
        one = st.checkbox("첫 주에 한 나라 차트에만 있던 곡만 보기", key="d1_score_single")
        cv = d["audio_cv_single"] if one else d["audio_cv"]
        st.plotly_chart(score_bars(["기본 정보 (연도·첫 나라)", "+ 첫 주 차트 반응", "+ 대표 소리 특징 11개", "+ 소리 특징 전체"],
                                   list(cv["roc_auc"]), [GRAY, SPREAD, SOUND, SOUND], f"음향 자료가 있는 곡 (n={int(cv['n'].iloc[0]):,}곡)"), width="stretch")
        st.caption("같은 아티스트의 곡이 배우는 쪽과 확인하는 쪽에 함께 들어가지 않도록 나눠 다섯 번 확인한 평균입니다.")
    st.markdown("- **첫 주 반응**을 더하면 두 그림 모두 맞히는 비율이 올라갑니다.\n"
                "- **소리**를 더하면 오르지 않고, 소리 특징을 모두 넣으면 오히려 떨어집니다. 쓸모없는 정보가 많아 헷갈리기 때문입니다.")
    bridge("퍼질 곡을 알려준 것은 소리가 아니라, 첫 주에 실제로 어느 나라에서 들렸는지였습니다. 국가 사이의 이주·언어와 확산 경로는 Data 2에서 이어서 살펴봅니다.")

    st.divider()
    with st.expander("자료와 한계"):
        st.markdown(
            "- 2017–2018년 Spotify 나라별 일간 차트(59개 나라, Global 차트는 나라 수에서 뺌). 곡은 Spotify 곡 번호로 구분했고, 처음 차트에 오른 날부터 90일을 모두 볼 수 있는 곡만 썼습니다.\n"
            "- 나라마다 차트를 기록하기 시작한 날이 달라, 기록이 없는 날을 '차트에 없었던 날'로 세지 않았습니다.\n"
            "- 같은 곡이 리믹스·재발매로 다른 곡 번호를 가진 경우는 따로 셉니다.\n"
            f"- ④·⑤의 음향 분석은 음향 자료가 붙은 곡(차트 곡의 {100 * ac['matched'] / ac['chart_tracks']:.0f}%)만 봅니다. 유명한 곡에 음향 자료가 더 많이 있을 수 있어 전체 곡으로 넓혀 말할 수 없습니다.")
    with st.expander("통계를 아는 사람용: 자세한 숫자와 방법"):
        st.markdown(
            "- ⑤ 왼쪽: 릿지 로지스틱, 학습 2017-01-02~10-03, 시간 간격(purge) 뒤 검증 2018-01-01~04-02의 ROC-AUC. 테스트 집단은 쓰지 않음.\n"
            "- ⑤ 오른쪽: 아티스트 분리 5겹 교차검증 ROC-AUC. A=연도·최초 시장, B=A+첫 주 차트 반응, C=B+대표 음향 11개, D=B+학습 자료에서 계산한 전체 음향 PCA.\n"
            "- ④: Essentia 음향 특징 830개 표준화 PCA. 막대는 선택한 가로축 점수의 5분위별 8–90일 신규 국가 진입 비율, 차이는 카이제곱 검정(자유도 4).")
