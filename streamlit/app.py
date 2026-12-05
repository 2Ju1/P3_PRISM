from pathlib import Path

import numpy as np
import pandas as pd
import plotly.express as px
import plotly.graph_objects as go
import streamlit as st
from PIL import Image

from data1_story import render_data1  # Data 1 화면 (R Shiny의 data1_story.R과 같은 6장면)


st.set_page_config(
    page_title="Sound to Spread",
    page_icon="🎵",
    layout="wide",
)

# 배포 저장소의 analysis_data에 파일이 있으면 그것을, 없으면 상위 폴더(로컬 프로젝트)의 analysis_data를 파일별로 쓴다.
# R Shiny(app.R)의 find_data()와 같은 규칙이다.
ROOT = Path(__file__).resolve().parent
DATA_ROOTS = [ROOT / "analysis_data", ROOT.parent / "analysis_data"]


def find_data(*parts):
    for root in DATA_ROOTS:
        path = root.joinpath(*parts)
        if path.exists():
            return path
    return DATA_ROOTS[0].joinpath(*parts)


def migration_file(*parts):
    return find_data("02_derived", "migration_network", *parts)


def lang_file(name):
    return migration_file("language_analysis", name)


# Data 1 확산 지도 전용(약 22MB). 없으면 Data 1의 확산 지도만 비활성화되고 Data 2는 그대로 작동한다.
ENTRIES_FILE = migration_file("track_country_first_entries_2017_2022.csv")
# Data 1 반복 경로 지도
ROUTES_FILE = migration_file("chart_transition_vs_migration_edges_2017_2022.csv")
MATCHED_FILE = migration_file("matched_markets.csv")
# Data 2: code/analyze_migration_language_transitions.py 결과
SIMILARITY_SUMMARY_FILE = migration_file("chart_similarity", "country_pair_chart_similarity_summary.csv")
SIMILARITY_COVERAGE_FILE = migration_file("chart_similarity", "country_month_coverage.csv")
SHOE_DIR = ROOT / "PRISM_Project2_deploy"
SHOE_IMAGE_DIR = SHOE_DIR / "shoes"
SHOE_META = SHOE_DIR / "shoes_meta.csv"

# ---- Data 2 공통 문구: R Shiny(app.R)의 같은 이름 상수와 문장을 맞춘다 ----------------
# 화면 문구는 통계 용어 없이 쓴다. 전문 수치는 맨 아래 "통계를 아는 사람용" 접기에만 둔다.
TXT_SAMPLE = "자료: Spotify 나라별 일간 차트 2017–2022 · 70개 나라 · 나라쌍 4,830개(A→B와 B→A를 따로 셈)"
TXT_SIMILARITY_SAMPLE = "56개 나라 · 나라쌍 1,540개"
TXT_CAUSAL = "함께 나타나는 경향을 보여줄 뿐, 이주가 노래를 퍼뜨린다는 원인과 결과를 증명하지는 않습니다. 이주량은 실제로 센 숫자가 아니라 추정치입니다."
TXT_TRANSITION_DEF = "한 곡이 A나라 차트에 먼저 오르고, 그 뒤 다른 날 B나라 차트에 처음 오르면 'A→B로 노래 1곡이 이어졌다'고 셉니다. 같은 날 오른 나라끼리는 순서를 정하지 않습니다."
TXT_RATIO_DEF = ("두 나라 사이에 특별한 관계가 없었다면 이어졌을 곡 수(보통)와 실제 곡 수를 비교한 값입니다. "
                 "예: 멕시코는 다른 나라로 모두 4,737곡을 넘겼고, 과테말라는 다른 나라들에서 모두 6,090곡을 받았습니다. "
                 "특별한 관계가 없다면 멕시코→과테말라는 약 69곡이어야 하는데, 실제로는 314곡이라 '보통보다 4.6배'입니다. "
                 "1배는 보통만큼, 0.5배는 보통의 절반입니다. 곡 수를 그대로 쓰면 노래를 많이 받는 큰 나라가 저절로 위에 오기 때문에 이렇게 비교합니다.")
TXT_LANG_DEF = "두 나라의 공용어(공식 언어)가 하나라도 같으면 '같은 말'입니다. 예: 멕시코–스페인(스페인어), 미국–영국(영어). 나라쌍 4,830개 중 534개가 같은 말입니다."
TXT_CONTROL_DEF = "이주가 많은 나라쌍과 적은 나라쌍을 공정하게 비교하려고, 나라 크기·거리·대륙·같은 말 여부가 비슷한 나라쌍끼리 비교한 것처럼 계산하는 것입니다."
TXT_MAIN = ("노래는 사람을 따라 퍼지는 것처럼 보입니다. 그런데 그중 절반쯤은 같은 말을 쓰는 나라끼리라서 생긴 것입니다. "
            "그래도 말이 다른 나라 사이에서는 사람이 많이 오갈수록 노래도 더 건너갑니다. 사람이 언어의 벽을 넘는 다리가 되는 셈입니다.")
TXT_STREAM = ("곡을 차트에 처음 오른 날의 재생 수로 세 그룹(적음·중간·많음)으로 나눴습니다. "
              "큰 히트곡이 이어진 곡 대부분을 차지하지만, 이주와의 관계는 세 그룹이 비슷합니다.")
TXT_LIMITS = """- 이주량은 나라쌍별 연간 추정치(2017–2022 평균)이며 실제로 센 숫자가 아닙니다.
- 개인이 실제로 무엇을 들었는지는 보지 않았습니다. 차트에 오른 순서만 봅니다.
- 2017년 이후에 Spotify가 들어온 15개 나라(예: 한국 2021년 2월)는 서비스 첫날 차트에 있던 곡이 모두 그날 '처음 오름'으로 기록됩니다. 이런 나라와 기록을 빼고 다시 계산해도 결론은 같았습니다(아래 표).
- '같은 말'은 공식 언어 기준이라 실제로 많이 쓰는 언어와 다를 수 있습니다(예: 미국의 스페인어는 공식 언어가 아니라 잡히지 않음)."""
TXT_STATS = """- 검정: 나라 이름표를 무작위로 999번 섞어 같은 계산을 반복하는 순열 검정(QAP, 다중회귀). p=.001은 999번에서 가능한 가장 작은 값입니다.
- 조건 맞추기: 출발·도착 나라 효과(나라 크기), 로그 거리, 같은 UN 지역, 공용어 공유를 넣은 다중회귀. 그림 ②는 편회귀(added-variable) 그림입니다.
- '이주 10배 → 노래 x배'는 log(1+이주)–log(1+전이) 회귀 기울기 b를 10^b로 바꾼 값입니다.
- ③의 차이 검정은 이주×공용어 상호작용(MRQAP, 이중 semi-partialling)입니다.
- ⑤의 겹침은 같은 달 두 나라 차트 곡 목록의 Jaccard 유사도 월평균입니다."""
CONTROL_LABELS = {"size": "나라 크기", "distance": "거리", "region": "같은 대륙", "language": "같은 말"}
LANG_COLORS = {0: "#5B7DB1", 1: "#D9822B"}
LANG_NAMES = {0: "다른 말", 1: "같은 말"}
MIN_RATIO_TRANSITIONS = 10
REGION_KO = {"Africa": "아프리카", "Americas": "아메리카", "Asia": "아시아", "Europe": "유럽", "Oceania": "오세아니아"}
NAMES_FILE = migration_file("app_support", "market_names_ko.csv")
GEO_LAYOUT = dict(showland=True, landcolor="#F1F3F5", showcountries=True, countrycolor="#D0D4D9", projection_type="natural earth")


def plain_chance(p):
    return "우연으로 보기 어려움" if p < 0.05 else "우연일 수도 있음"


def times(value):
    return f"{value:.2f}배"


def vs_usual(value):
    return f"보통보다 {value:.1f}배"


def fmt_r(value):
    return f"{value:.3f}"


def fmt_p(value):
    return f"{value:.3f}".lstrip("0") if value < 1 else "1.000"


@st.cache_data(show_spinner="국가별 최초 차트 진입 기록을 불러오는 중입니다...")
def load_chart_entries():
    if not ENTRIES_FILE.exists():
        return None
    entries = pd.read_csv(ENTRIES_FILE)
    entries["first_chart_date_in_window"] = pd.to_datetime(entries["first_chart_date_in_window"], errors="coerce")
    return entries


@st.cache_data
def load_routes():
    return pd.read_csv(ROUTES_FILE), pd.read_csv(MATCHED_FILE)


@st.cache_data(show_spinner="Data 2 분석 결과를 불러오는 중입니다...")
def load_language_data():
    f = lambda name: pd.read_csv(lang_file(name))
    lookup = f("market_language_lookup.csv")
    points, stream_points = f("control_switch_points.csv"), f("stream_group_points.csv")
    official = lookup.set_index("market")["official_languages"].str.split().apply(set).to_dict()
    sim = pd.read_csv(SIMILARITY_SUMMARY_FILE)
    sim["shared_official_language"] = [int(bool(official.get(a, set()) & official.get(b, set()))) for a, b in zip(sim["country_a"], sim["country_b"])]
    ranges = lambda d: {"x": [d["migration_adjusted_log1p"].min(), d["migration_adjusted_log1p"].max()],
                        "y": [d["transitions_adjusted_log1p"].min(), d["transitions_adjusted_log1p"].max()]}
    return {
        "pairs": f("language_pair_features.csv"), "lookup": lookup,
        "iso": pd.read_csv(MATCHED_FILE).set_index("spotify_iso2")["migration_iso3"].to_dict(),
        "switch": f("control_switch_summary.csv"), "points": points, "point_ranges": ranges(points),
        "interaction": f("migration_language_interaction.csv"), "bins": f("migration_language_bins.csv"),
        "heat": f("flow_heatmaps.csv"),
        "stream": f("stream_group_language_qap.csv"), "stream_points": stream_points, "stream_ranges": ranges(stream_points),
        "sim_ladder": f("similarity_control_ladder.csv"), "sim_medians": f("similarity_by_language_region.csv"), "similarity": sim,
        "coverage": pd.read_csv(SIMILARITY_COVERAGE_FILE) if SIMILARITY_COVERAGE_FILE.exists() else None,
        "robustness": f("robustness_language_censoring.csv"), "annual": f("annual_association_active_markets.csv"),
    }


@st.cache_resource(show_spinner="신발 이미지 PCA 모델을 준비하는 중입니다...")
def load_shoe_model():
    metadata = pd.read_csv(SHOE_META).sort_values("id").reset_index(drop=True)
    paths = [SHOE_IMAGE_DIR / f"{int(image_id):04d}.png" for image_id in metadata["id"]]
    if any(not path.exists() for path in paths):
        missing = [str(path) for path in paths if not path.exists()][:5]
        raise FileNotFoundError(f"신발 이미지가 없습니다: {missing}")

    image_size = 64
    X = np.stack([
        np.asarray(Image.open(path).convert("L").resize((image_size, image_size)), dtype=np.float32).reshape(-1) / 255.0
        for path in paths
    ])
    mean = X.mean(axis=0)
    centered = X - mean

    # scikit-learn 없이도 R Shiny의 PCA 검색을 재현하기 위한 randomized SVD.
    rng = np.random.default_rng(39209)
    rank = min(100, centered.shape[0] - 1)
    oversample = min(15, centered.shape[1] - rank)
    random_projection = rng.normal(size=(centered.shape[1], rank + oversample)).astype(np.float32)
    sample = centered @ random_projection
    for _ in range(2):
        sample = centered @ (centered.T @ sample)
    Q, _ = np.linalg.qr(sample)
    small = Q.T @ centered
    _, singular_values, components = np.linalg.svd(small, full_matrices=False)
    components = components[:rank]
    scores = centered @ components.T
    explained = (singular_values[:rank] ** 2) / np.sum(centered ** 2)
    return {
        "metadata": metadata,
        "paths": paths,
        "mean": mean,
        "components": components,
        "scores": scores,
        "explained": explained,
    }


def shoe_query_scores(model, pixels):
    return (pixels - model["mean"]) @ model["components"].T


def shoe_matches(model, pixels, k, exclude_row=None):
    query = shoe_query_scores(model, pixels)[:k]
    catalogue = model["scores"][:, :k]
    distances = np.linalg.norm(catalogue - query, axis=1)
    if exclude_row is not None:
        distances[exclude_row] = np.inf
    rows = np.argsort(distances)[:5]
    return rows, distances[rows]


def shoe_image_from_pixels(pixels):
    image = (np.clip(pixels, 0, 1).reshape(64, 64) * 255).astype(np.uint8)
    return Image.fromarray(image, mode="L")


def shoe_component_image(component):
    """Render a signed PCA component without clipping negative values to black."""
    component = np.asarray(component).reshape(64, 64)
    limit = np.max(np.abs(component))
    if limit == 0:
        normalized = np.full_like(component, 0.5)
    else:
        # 0.5 is the zero baseline; negative and positive loadings remain visible.
        normalized = 0.5 + 0.5 * (component / limit)
    return Image.fromarray(
        (np.clip(normalized, 0, 1) * 255).astype(np.uint8),
        mode="L",
    )


def require_files():
    required = [SHOE_META, SHOE_IMAGE_DIR / "0001.png"]
    missing = [str(path) for path in required if not path.exists()]
    if missing:
        st.error("분석 결과 파일이 없습니다. 먼저 아래 코드를 실행하세요.")
        st.code("Check the shoe PCA assets.")
        with st.expander("Missing files"):
            st.write(missing)
        st.stop()


# ---- Data 2 그림 도우미 ------------------------------------------------------------------
def switch_row(switch, size, distance, region, language):
    mask = (switch["control_size"].eq(size) & switch["control_distance"].eq(distance)
            & switch["control_region"].eq(region) & switch["control_language"].eq(language))
    return switch.loc[mask].iloc[0]


@st.cache_resource
def load_korean_names():
    return pd.read_csv(NAMES_FILE).set_index("market")["name_ko"].to_dict() if NAMES_FILE.exists() else {}


def ko(code):
    """나라 코드(MX)를 한글 이름(멕시코)으로. 이름표가 없으면 코드를 그대로 쓴다."""
    return load_korean_names().get(code, code)


def market_label(lookup, code):
    bloc = lookup.loc[lookup["market"].eq(code), "language_bloc"].iloc[0]
    return f"{ko(code)} ({bloc}권)" if bloc != "기타" else ko(code)


def flow_map(df, value, title, fmt):
    """출발 나라에서 도착 나라로 가는 선. 굵기 = 값, 색 = 같은 말 여부."""
    lang = load_language_data()
    iso = lang["iso"]
    fig = go.Figure()
    vmax = float(df[value].max()) if len(df) else 1.0
    for row in df.itertuples():
        v = getattr(row, value)
        fig.add_trace(go.Scattergeo(
            locations=[iso.get(row.source_market), iso.get(row.target_market)], locationmode="ISO-3", mode="lines",
            line=dict(width=1.5 + 6.5 * v / vmax, color=LANG_COLORS[row.shared_official_language]), opacity=0.75,
            hovertemplate=f"{ko(row.source_market)} → {ko(row.target_market)}<br>{fmt.format(v)}<br>{LANG_NAMES[row.shared_official_language]}<extra></extra>",
            showlegend=False))
    if len(df):
        fig.add_trace(go.Scattergeo(
            locations=[iso.get(t) for t in df["target_market"]], locationmode="ISO-3", mode="markers+text",
            text=[ko(t) for t in df["target_market"]], textposition="top center",
            marker=dict(size=7, color=[LANG_COLORS[s] for s in df["shared_official_language"]]), hoverinfo="skip", showlegend=False))
        fig.add_trace(go.Scattergeo(locations=[iso.get(df["source_market"].iloc[0])], locationmode="ISO-3", mode="markers",
                                    marker=dict(size=13, color="#222", symbol="star"), hoverinfo="skip", showlegend=False))
    for shared in [1, 0]:
        fig.add_trace(go.Scattergeo(lon=[None], lat=[None], mode="lines", line=dict(color=LANG_COLORS[shared], width=4), name=LANG_NAMES[shared]))
    fig.update_layout(title=title, height=400, margin=dict(l=0, r=0, t=45, b=0), geo=GEO_LAYOUT,
                      legend=dict(orientation="h", y=-0.02, x=0))
    return fig


def adjusted_scatter(pts, slope, ranges, title):
    """조건을 맞춘 뒤 남은 이주량과 노래 양. 선이 가파를수록 이주가 많은 곳에 노래도 많이 간다."""
    fig = go.Figure()
    for shared in [0, 1]:
        sub = pts.loc[pts["shared_official_language"].eq(shared)]
        fig.add_trace(go.Scatter(
            x=sub["migration_adjusted_log1p"], y=sub["transitions_adjusted_log1p"], mode="markers", name=LANG_NAMES[shared],
            marker=dict(size=4, color=LANG_COLORS[shared], opacity=0.35 if shared == 0 else 0.6),
            customdata=[f"{ko(a)} → {ko(b)}" for a, b in zip(sub["source_market"], sub["target_market"])], hovertemplate="%{customdata}<extra></extra>"))
    xbar, ybar = pts["migration_adjusted_log1p"].mean(), pts["transitions_adjusted_log1p"].mean()
    xs = np.array(ranges["x"])
    fig.add_trace(go.Scatter(x=xs, y=ybar + slope * (xs - xbar), mode="lines", line=dict(color="#111", width=3), name="추세선", hoverinfo="skip"))
    fig.update_layout(title=title, height=460, margin=dict(t=60),
                      xaxis=dict(title="이주한 사람 (조건을 맞춘 뒤) · 적음 → 많음", range=ranges["x"], showticklabels=False, zeroline=False),
                      yaxis=dict(title="이어진 노래 (조건을 맞춘 뒤) · 적음 → 많음", range=ranges["y"], showticklabels=False, zeroline=False),
                      legend=dict(orientation="h", y=1.02, x=0, yanchor="bottom"))
    return fig


LADDER_COMBOS = [0, 8, 12, 14, 15]  # 아무것도 안 맞춤 → 나라 크기 → +거리 → +대륙 → +같은 말
LADDER_LABELS = ["아무것도 안 맞춤", "나라 크기 맞춤", "+ 거리", "+ 대륙", "+ 같은 말"]


def ladder_chart(switch, current):
    extra = current not in LADDER_COMBOS
    ids = LADDER_COMBOS + ([current] if extra else [])
    d = switch.set_index("combo_id").loc[ids].reset_index()
    labels = LADDER_LABELS + (["지금 고른 조건"] if extra else [])
    mult = d["transitions_multiplier_for_10x_migration"]
    fig = go.Figure(go.Bar(
        y=labels, x=mult - 1, base=1, orientation="h",
        marker_color=["#D9822B" if c == current else "#C9CED6" for c in d["combo_id"]],
        text=[f"{m:.2f}배" for m in mult], textposition="outside",
        customdata=d["controls_label"].str.replace("공용어", "같은 말"), hovertemplate="맞춘 조건: %{customdata}<br>이주 10배 → 노래 %{text}<extra></extra>"))
    fig.update_layout(title="조건을 하나씩 맞추면 (주황 = 지금)", xaxis=dict(title="이주가 10배 많을 때 노래는 몇 배?", range=[1, 1.85]),
                      yaxis=dict(autorange="reversed", automargin=True), height=460, margin=dict(t=60))
    return fig


MIGRATION_LEVELS = ["아주 적음", "적음", "보통", "많음", "아주 많음"]


def language_line_chart(bins, band):
    ref = bins.loc[bins["distance_band"].eq("전체") & bins["shared_official_language"].eq(0)].set_index("migration_quintile")
    ticks = [f"{MIGRATION_LEVELS[q - 1]}<br>{ref.loc[q, 'migration_min']:,.0f}–{ref.loc[q, 'migration_max']:,.0f}명" for q in range(1, 6)]
    d = bins.loc[bins["distance_band"].eq(band)]
    fig = go.Figure()
    for shared in [1, 0]:
        sub = d.loc[d["shared_official_language"].eq(shared)].sort_values("migration_quintile")
        color = LANG_COLORS[shared]
        fig.add_trace(go.Scatter(
            x=sub["migration_quintile"], y=sub["median_observed_expected"], mode="lines+markers", name=f"{LANG_NAMES[shared]}을 쓰는 나라쌍",
            line=dict(color=color, width=4),
            marker=dict(size=13, color=color, opacity=[1.0 if n >= 20 else 0.3 for n in sub["directed_pairs"]]),
            customdata=sub["directed_pairs"],
            hovertemplate="가운데 값: 보통보다 %{y:.1f}배<br>나라쌍 %{customdata}개<extra></extra>"))
    fig.add_hline(y=1, line_dash="dot", line_color="#888", annotation_text="보통만큼 (1배)", annotation_position="bottom right")
    fig.update_layout(title=f"사람이 많이 오갈수록 노래는? (거리: {band})", height=440, margin=dict(t=60),
                      xaxis=dict(title="두 나라 사이 이주한 사람 수", tickvals=list(range(1, 6)), ticktext=ticks),
                      yaxis=dict(title="노래가 이어진 정도 (보통보다 몇 배)", range=[0, 3]), legend=dict(orientation="h", y=1.02, x=0, yanchor="bottom"))
    return fig


def heat_order(lookup, grouping):
    col = "un_region" if grouping == "un_region" else "language_bloc"
    counts = lookup[col].value_counts()
    names = sorted(counts.index) if grouping == "un_region" else [g for g in counts.index if g != "기타"] + (["기타"] if "기타" in counts.index else [])
    return [(g, int(counts[g])) for g in names]


def heat_figure(heat, flow, order, title):
    """클릭할 수 있도록 정사각형 점으로 그린 표. 색 = 예상의 몇 배(1/8–8배에서 자름)."""
    d = heat.loc[heat["flow"].eq(flow)].dropna(subset=["ratio"])
    names = [g for g, _ in order]
    label = {g: f"{REGION_KO.get(g, g)} ({n})" for g, n in order}
    z = np.clip(np.log2(d["ratio"].clip(lower=1e-6)), -3, 3)
    size = max(18, min(52, 380 // len(names)))
    fig = go.Figure(go.Scatter(
        x=d["target_group"].map(label), y=d["source_group"].map(label), mode="markers+text",
        marker=dict(symbol="square", size=size, color=z, cmin=-3, cmax=3,
                    colorscale=[[0, "#2166AC"], [0.5, "#F7F7F7"], [1, "#B2182B"]],
                    colorbar=dict(title="보통보다", tickvals=[-3, -2, -1, 0, 1, 2, 3], ticktext=["1/8배", "1/4배", "1/2배", "1배", "2배", "4배", "8배"])),
        text=["<0.1" if r < 0.1 else (f"{r:.1f}" if r < 10 else f"{r:.0f}") for r in d["ratio"]],
        textfont=dict(size=9, color=[("#E8E8E8" if abs(v) >= 2 else "#111") if n >= 10 else ("#CFCFCF" if abs(v) >= 2 else "#8A8A8A")
                                     for v, n in zip(z, d["directed_pairs"])]),
        customdata=np.column_stack([d["source_group"], d["target_group"], d["directed_pairs"], d["observed"],
                                    d["source_group"].map(lambda g: REGION_KO.get(g, g)), d["target_group"].map(lambda g: REGION_KO.get(g, g))]),
        hovertemplate="%{customdata[4]} → %{customdata[5]}<br>보통보다 %{text}배<br>나라쌍 %{customdata[2]}개 (10개 미만은 흐린 글씨)<extra></extra>"))
    cats = [label[g] for g in names]
    fig.update_layout(title=title, height=460, margin=dict(t=50),
                      xaxis=dict(title="도착", categoryorder="array", categoryarray=cats, tickangle=-40),
                      yaxis=dict(title="출발", categoryorder="array", categoryarray=cats[::-1], automargin=True))
    return fig


def make_heat_callback(key):
    def callback():
        points = st.session_state[key]["selection"]["points"]
        if points:
            custom = points[0].get("customdata")
            grouping = "un_region" if st.session_state.get("heat_grouping", "대륙").startswith("대륙") else "language_bloc"
            st.session_state["heat_cell"] = {"grouping": grouping, "source": custom[0], "target": custom[1]}
    return callback


def on_origin_point_select():
    points = st.session_state["origin_scatter"]["selection"]["points"]
    if points:
        custom = points[0].get("customdata")
        st.session_state["flow_target"] = custom[0] if isinstance(custom, (list, tuple)) else custom


def route_table(df):
    return pd.DataFrame({
        "경로": [f"{ko(a)} → {ko(b)}" for a, b in zip(df["source_market"], df["target_market"])],
        "이어진 노래 (곡)": df["chart_transition_tracks"],
        "이주한 사람 (추정, 명)": df["migration_flow_estimate"].round(0),
        "보통보다 몇 배": df["observed_expected_ratio"].round(1),
        "같은 말?": np.where(df["shared_official_language"].eq(1), "같음", "다름"),
    })


def rank_compare(people, songs, right_labels, right_title, origin):
    """왼쪽 = 사람이 많이 가는 순서, 오른쪽 = 노래가 많이 가는 순서. 양쪽에 다 나온 나라는 선으로 잇는다."""
    p_rank = {t: i for i, t in enumerate(people["target_market"])}
    s_rank = {t: i for i, t in enumerate(songs["target_market"])}
    both = set(p_rank) & set(s_rank)
    fig = go.Figure()
    for t in both:
        shared = int(people.loc[people["target_market"].eq(t), "shared_official_language"].iloc[0])
        fig.add_trace(go.Scatter(x=[0, 1], y=[p_rank[t], s_rank[t]], mode="lines", line=dict(color=LANG_COLORS[shared], width=3),
                                 opacity=0.8, hoverinfo="skip", showlegend=False))
    left = [f"{ko(r.target_market)}  {r.migration_flow_estimate:,.0f}명  {i + 1}" for i, r in enumerate(people.itertuples())]
    right = [f"{i + 1}  {ko(r.target_market)}  {lab}" for i, (r, lab) in enumerate(zip(songs.itertuples(), right_labels))]
    for x, df, pos, labels in [(0, people, "middle left", left), (1, songs, "middle right", right)]:
        rows = list(df.itertuples())
        fig.add_trace(go.Scatter(
            x=[x] * len(rows), y=list(range(len(rows))), mode="markers+text", text=labels, textposition=pos,
            textfont=dict(size=14, color=[LANG_COLORS[r.shared_official_language] for r in rows]),
            marker=dict(size=[16 if r.target_market in both else 10 for r in rows], color=[LANG_COLORS[r.shared_official_language] for r in rows],
                        opacity=[1.0 if r.target_market in both else 0.45 for r in rows]),
            hoverinfo="skip", showlegend=False))
    for shared in [1, 0]:
        fig.add_trace(go.Scatter(x=[None], y=[None], mode="markers", marker=dict(size=12, color=LANG_COLORS[shared]),
                                 name=f"{ko(origin)}와 같은 말" if shared else f"{ko(origin)}와 다른 말"))
    n = max(len(people), len(songs), 1)
    fig.update_layout(height=110 + 38 * n, margin=dict(l=10, r=10, t=10, b=10),
                      xaxis=dict(visible=False, range=[-1.2, 2.2]), yaxis=dict(visible=False, range=[n - 0.5, -1.4]),
                      legend=dict(orientation="h", y=-0.02, x=0.5, xanchor="center", yanchor="top", font=dict(size=14)),
                      annotations=[dict(x=0, y=-0.9, text="<b>사람이 많이 이주한 순서</b>", showarrow=False, xanchor="right", font=dict(size=15)),
                                   dict(x=1, y=-0.9, text=f"<b>{right_title}</b>", showarrow=False, xanchor="left", font=dict(size=15))])
    return fig


def similarity_map(top, focus, sim_max):
    fig = go.Figure()
    for row in top.itertuples():
        first = row.country_a == focus
        lon = [row.longitude_a, row.longitude_b] if first else [row.longitude_b, row.longitude_a]
        lat = [row.latitude_a, row.latitude_b] if first else [row.latitude_b, row.latitude_a]
        fig.add_trace(go.Scattergeo(
            lon=lon, lat=lat, mode="lines", opacity=0.7,
            line=dict(width=1 + 8 * row.similarity / sim_max, color=LANG_COLORS[row.shared_official_language]),
            hovertemplate=f"{ko(focus)} ↔ {ko(row.other_country)}<br>겹치는 비율 {100 * row.similarity:.0f}% (한 달 평균 {row.mean_shared_tracks:.0f}곡)<br>{LANG_NAMES[row.shared_official_language]}<extra></extra>",
            showlegend=False))
    ends = pd.DataFrame({"country": top["other_country"],
                         "lon": np.where(top["country_a"].eq(focus), top["longitude_b"], top["longitude_a"]),
                         "lat": np.where(top["country_a"].eq(focus), top["latitude_b"], top["latitude_a"])})
    fig.add_trace(go.Scattergeo(lon=ends["lon"], lat=ends["lat"], text=[ko(c) for c in ends["country"]], mode="markers+text", textposition="top center",
                                marker=dict(size=7, color="#444"), hoverinfo="skip", showlegend=False))
    for shared in [1, 0]:
        fig.add_trace(go.Scattergeo(lon=[None], lat=[None], mode="lines", line=dict(color=LANG_COLORS[shared], width=4), name=LANG_NAMES[shared]))
    fig.update_layout(title=f"{ko(focus)}와 차트에 같은 곡이 많이 오르는 나라 (선 굵기 = 겹치는 비율)", height=460, margin=dict(l=0, r=0, t=45, b=0),
                      geo=GEO_LAYOUT, legend=dict(orientation="h", y=-0.02, x=0))
    return fig



require_files()

st.title("Sound to Spread")
st.subheader("곡의 소리와 국가 간 차트 확산")
st.caption("Data 1은 곡이 나라별 차트에 처음 오르는 순서를, Data 2는 노래가 사람(이주)과 말(언어) 중 무엇을 따라 퍼지는지를 봅니다.")

with st.sidebar:
    st.header("탐색 설정")
    st.markdown("Data 1: Spotify 차트의 곡별 최초 진입. Data 2: 노래는 사람을 따라갈까, 말을 따라갈까?")
    st.caption(TXT_CAUSAL)

tab_shoe, tab1, tab2, tab_ai = st.tabs(["PCA", "Data 1 · Stay or Spread", "Data 2 · Migration & Language", "AI"])

with tab_shoe:
    st.markdown("### 신발 이미지 PCA 검색")
    st.write("R Shiny에서 사용하던 2,000개 신발 카탈로그를 64×64 흑백 이미지로 바꾸고, PCA 공간에서 가까운 신발을 찾습니다.")
    model = load_shoe_model()
    metadata = model["metadata"]

    shoe_left, shoe_right = st.columns([1, 3])
    with shoe_left:
        source = st.radio("사진 선택", ["카탈로그", "업로드"], horizontal=True)
        k = st.slider("사용할 PCA 개수 (K)", min_value=1, max_value=100, value=42)
        selected_row = None
        if source == "카탈로그":
            selected_id = st.number_input("카탈로그 ID", min_value=1, max_value=int(metadata["id"].max()), value=1, step=1)
            selected_row = int(metadata.index[metadata["id"].eq(selected_id)][0])
            query_pixels = np.asarray(Image.open(model["paths"][selected_row]).convert("L").resize((64, 64)), dtype=np.float32).reshape(-1) / 255.0
            query_label = metadata.loc[selected_row, "category"]
        else:
            upload = st.file_uploader("JPG 또는 PNG 업로드", type=["jpg", "jpeg", "png"])
            if upload is None:
                st.info("검색할 신발 이미지를 업로드하세요.")
                st.stop()
            query_pixels = np.asarray(Image.open(upload).convert("L").resize((64, 64)), dtype=np.float32).reshape(-1) / 255.0
            query_label = "업로드 이미지"

        rows, distances = shoe_matches(model, query_pixels, k, selected_row)
        votes = metadata.iloc[rows]["category"].value_counts()
        prediction = votes.index[0]
        st.metric("예측 카테고리", prediction)
        st.caption(f"검색 기준 K={k} · 입력 유형: {query_label}")

    with shoe_right:
        image_cols = st.columns(4)
        image_cols[0].image(shoe_image_from_pixels(query_pixels), caption="Query", width="stretch")
        image_cols[1].image(shoe_image_from_pixels(model["mean"]), caption="Average shoe", width="stretch")
        reconstruction = model["mean"] + shoe_query_scores(model, query_pixels)[:k] @ model["components"][:k]
        image_cols[2].image(shoe_image_from_pixels(reconstruction), caption=f"Reconstruction K={k}", width="stretch")
        image_cols[3].image(shoe_component_image(model["components"][0]), caption="PC1 pattern", width="stretch")

        st.markdown("#### 가장 가까운 신발 5개")
        match_cols = st.columns(5)
        for col, row, distance in zip(match_cols, rows, distances):
            col.image(model["paths"][row], caption=f"#{int(metadata.loc[row, 'id'])} · {metadata.loc[row, 'category']}\nd={distance:.3f}", width="stretch")

    shoe_pca_left, shoe_pca_right = st.columns(2)
    with shoe_pca_left:
        shoe_scores = pd.DataFrame({"PC1": model["scores"][:, 0], "PC2": model["scores"][:, 1], "category": metadata["category"], "id": metadata["id"]})
        fig_shoe_pca = px.scatter(shoe_scores.sample(min(1200, len(shoe_scores)), random_state=42), x="PC1", y="PC2", color="category", hover_data=["id"], title="신발 카탈로그 PCA 공간")
        query_score = shoe_query_scores(model, query_pixels)
        fig_shoe_pca.add_trace(go.Scatter(x=[query_score[0]], y=[query_score[1]], mode="markers", marker=dict(size=15, color="black", symbol="x"), name="Query"))
        fig_shoe_pca.update_layout(height=460)
        st.plotly_chart(fig_shoe_pca, width="stretch")
    with shoe_pca_right:
        variance = pd.DataFrame({"component": [f"PC{i + 1}" for i in range(min(20, len(model["explained"])))], "explained": model["explained"][:20]})
        variance["cumulative"] = variance["explained"].cumsum()
        fig_shoe_variance = go.Figure()
        fig_shoe_variance.add_bar(x=variance["component"], y=variance["explained"], name="개별 설명력")
        fig_shoe_variance.add_scatter(x=variance["component"], y=variance["cumulative"], mode="lines+markers", name="누적 설명력", yaxis="y2")
        fig_shoe_variance.update_layout(title="신발 PCA 설명력", height=460, yaxis=dict(title="개별"), yaxis2=dict(title="누적", overlaying="y", side="right", range=[0, 1]))
        st.plotly_chart(fig_shoe_variance, width="stretch")


with tab1:
    # Data 1: 오래 남는 곡과 멀리 퍼지는 곡은 다를까? (data1_story.py)
    render_data1(load_language_data(), ko)


with tab2:
    lang = load_language_data()
    pairs, lookup = lang["pairs"], lang["lookup"]
    switch, inter = lang["switch"], lang["interaction"]
    base_row = switch_row(switch, True, True, True, False)
    full_row = switch_row(switch, True, True, True, True)
    inter_row = inter.loc[inter["term"].eq("migration_x_shared_official_language")].iloc[0]
    mult_diff, mult_same = 10 ** inter_row["slope_different_language"], 10 ** inter_row["slope_shared_language"]

    st.markdown("### Data 2 · 노래는 사람을 따라갈까, 말을 따라갈까?")
    st.caption(TXT_SAMPLE)
    st.info(TXT_MAIN)
    k1, k2, k3 = st.columns(3)
    k1.metric("이주한 사람이 10배 많은 나라쌍이면, 노래는", f"{base_row['transitions_multiplier_for_10x_migration']:.2f}배",
              "나라 크기·거리·대륙을 맞춘 뒤", delta_color="off")
    k2.metric("같은 말을 쓰는지까지 맞추면", f"{full_row['transitions_multiplier_for_10x_migration']:.2f}배",
              "줄어든 만큼이 '같은 말' 몫", delta_color="off")
    k3.metric("이주 10배일 때 노래: 다른 말 / 같은 말", f"{mult_diff:.2f}배 / {mult_same:.2f}배",
              "말이 다를 때 사람이 더 중요", delta_color="off")
    with st.expander("처음 보는 분을 위한 낱말 풀이"):
        st.markdown(f"- **노래가 이어짐**: {TXT_TRANSITION_DEF}\n- **보통보다 몇 배**: {TXT_RATIO_DEF}\n"
                    f"- **같은 말**: {TXT_LANG_DEF}\n- **조건을 맞춘다**: {TXT_CONTROL_DEF}")

    # ------------------------------------------------------------------ ① 보기
    st.divider()
    st.markdown("#### ① 사람이 가는 곳과 노래가 가는 곳은 같을까?")
    st.caption("한 나라를 골라, 그 나라에서 사람이 많이 가는 곳(왼쪽)과 노래가 많이 가는 곳(오른쪽)을 나란히 봅니다. 주황 선은 같은 말, 파랑 선은 다른 말을 쓰는 나라입니다.")
    markets = sorted(lookup["market"])
    fc1, fc2, fc3 = st.columns([1.2, 1, 1.4])
    origin = fc1.selectbox("출발 나라", markets, index=markets.index("MX"), key="flow_country", format_func=lambda c: market_label(lookup, c))
    top_n = fc2.slider("보여줄 나라 수", 3, 15, 8, key="flow_top_n")
    song_metric = fc3.radio("노래 지도 기준", ["나라 크기에 비해 많이 간 곳", "곡 수가 많은 곳"], horizontal=True, key="flow_song_metric")
    out = pairs.loc[pairs["source_market"].eq(origin)]
    people = out.nlargest(top_n, "migration_flow_estimate")
    if song_metric.startswith("나라 크기"):
        songs = out.loc[out["chart_transition_tracks"].ge(MIN_RATIO_TRANSITIONS)].nlargest(top_n, "observed_expected_ratio")
        song_value, song_title, song_fmt = "observed_expected_ratio", "노래: 나라 크기에 비해 많이 간 곳", "보통보다 {:.1f}배"
    else:
        songs = out.nlargest(top_n, "chart_transition_tracks")
        song_value, song_title, song_fmt = "chart_transition_tracks", "노래: 이어진 곡 수가 많은 곳", "{:,.0f}곡"
    m_left, m_right = st.columns(2)
    m_left.plotly_chart(flow_map(people, "migration_flow_estimate", f"사람: {ko(origin)}에서 많이 이주한 곳", "{:,.0f}명 (추정)"),
                        width="stretch", key="flow_map_people")
    m_right.plotly_chart(flow_map(songs, song_value, song_title, song_fmt), width="stretch", key="flow_map_songs")
    overlap = sorted(set(people["target_market"]) & set(songs["target_market"]))
    o1, o2, o3 = st.columns(3)
    o1.metric("두 지도에 모두 나온 나라", f"{len(overlap)}곳 / {len(people)}곳", ", ".join(ko(c) for c in overlap) if overlap else "없음", delta_color="off")
    o2.metric("사람이 많이 가는 곳 중 같은 말", f"{int(people['shared_official_language'].sum())}곳 / {len(people)}곳")
    o3.metric("노래가 많이 가는 곳 중 같은 말", f"{int(songs['shared_official_language'].sum())}곳 / {len(songs)}곳")
    p_same, s_same = int(people["shared_official_language"].sum()), int(songs["shared_official_language"].sum())
    st.markdown(f"##### {ko(origin)} 사람이 많이 가는 {len(people)}곳 중 노래도 많이 가는 곳은 {len(overlap)}곳뿐입니다. "
                f"사람이 가는 곳은 {p_same}곳이 같은 말을 쓰지만, 노래가 많이 가는 곳은 {s_same}곳이 같은 말을 씁니다.")
    if song_value == "observed_expected_ratio":
        right_labels = [f"보통보다 {r:.1f}배 ({c:,}곡)" for r, c in zip(songs["observed_expected_ratio"], songs["chart_transition_tracks"])]
        right_title = "노래가 나라 크기에 비해 많이 간 순서"
    else:
        right_labels = [f"{c:,}곡" for c in songs["chart_transition_tracks"]]
        right_title = "노래가 많이 간 순서 (곡 수)"
    st.plotly_chart(rank_compare(people, songs, right_labels, right_title, origin), width="stretch", key="flow_rank_compare")
    st.caption("양쪽에 다 나온 나라만 선으로 이었습니다. 선이 적을수록 사람이 가는 곳과 노래가 가는 곳이 다르다는 뜻입니다. "
               "'보통보다 몇 배'는 두 나라 사이에 특별한 관계가 없었다면 이어졌을 곡 수와 비교한 값입니다(위 낱말 풀이 참고).")

    sc_left, sc_right = st.columns([1.6, 1])
    with sc_left:
        fig_origin = go.Figure()
        for shared in [0, 1]:
            sub = out.loc[out["shared_official_language"].eq(shared)]
            fig_origin.add_trace(go.Scatter(
                x=sub["migration_flow_estimate"] + 1, y=sub["observed_expected_ratio"], mode="markers+text",
                text=[ko(t) for t in sub["target_market"]], textposition="top center", textfont=dict(size=9, color="#666"),
                marker=dict(size=10, color=LANG_COLORS[shared], opacity=0.85, line=dict(width=0.5, color="#333")),
                customdata=np.column_stack([sub["target_market"], sub["chart_transition_tracks"], sub["migration_flow_estimate"],
                                            [ko(t) for t in sub["target_market"]], sub["expected_transitions"]]),
                hovertemplate=f"{ko(origin)} → %{{customdata[3]}}<br>이주한 사람 %{{customdata[2]:,.0f}}명 (추정)<br>"
                              "이어진 노래 %{customdata[1]:,}곡 (보통이라면 %{customdata[4]:,.0f}곡)<br>보통보다 %{y:.1f}배<extra></extra>",
                name=LANG_NAMES[shared]))
        fig_origin.add_hline(y=1, line_dash="dot", line_color="#888", annotation_text="보통만큼 (1배)", annotation_position="bottom right")
        fig_origin.update_layout(title=f"{ko(origin)}에서 가는 모든 나라 · 점을 누르면 오른쪽에 자세히",
                                 xaxis=dict(title="이주한 사람 (명, 눈금이 10배씩 커짐)", type="log"), yaxis=dict(title="노래가 이어진 정도 (보통보다 몇 배)"),
                                 height=440, legend=dict(orientation="h", y=1.02, x=0, yanchor="bottom"), margin=dict(t=70))
        st.plotly_chart(fig_origin, width="stretch", key="origin_scatter", on_select=on_origin_point_select, selection_mode="points")
    with sc_right:
        targets = out.sort_values("migration_flow_estimate", ascending=False)["target_market"].tolist()
        if st.session_state.get("flow_target") not in targets:
            st.session_state["flow_target"] = songs["target_market"].iloc[0] if len(songs) else targets[0]
        target = st.selectbox("도착 나라", targets, key="flow_target", format_func=ko)
        fwd = out.loc[out["target_market"].eq(target)].iloc[0]
        rev = pairs.loc[pairs["source_market"].eq(target) & pairs["target_market"].eq(origin)].iloc[0]
        st.dataframe(pd.DataFrame({
            "": ["이주한 사람 (추정)", "이어진 노래", "보통이라면", "보통보다 몇 배", "같은 말?", "거리"],
            f"{ko(origin)} → {ko(target)}": [f"{fwd.migration_flow_estimate:,.0f}명", f"{fwd.chart_transition_tracks:,}곡", f"{fwd.expected_transitions:,.0f}곡",
                                             vs_usual(fwd.observed_expected_ratio), "같음" if fwd.shared_official_language else "다름", f"{fwd.distance_km:,.0f}km"],
            f"반대로 {ko(target)} → {ko(origin)}": [f"{rev.migration_flow_estimate:,.0f}명", f"{rev.chart_transition_tracks:,}곡", f"{rev.expected_transitions:,.0f}곡",
                                                   vs_usual(rev.observed_expected_ratio), "", ""],
        }), hide_index=True, width="stretch")
        st.caption(f"{ko(origin)} 공식 언어: {fwd.source_official_languages} · {ko(target)} 공식 언어: {fwd.target_official_languages} (언어 코드)")
    st.success("➜ 노래가 많이 가는 곳은 사람이 많이 가는 곳과 겹치기도 하지만, 같은 말을 쓰는 나라가 유난히 많습니다. "
               "그렇다면 노래가 사람을 따라간 걸까요, 말을 따라간 걸까요? ②에서 따져 봅니다.")

    # ------------------------------------------------------------------ ② 의심하기
    st.divider()
    st.markdown("#### ② 사람 때문일까, 같은 말을 써서일까?")
    st.caption("사람이 많이 오가는 나라끼리는 같은 말을 쓰는 경우가 많아서, 둘의 효과가 섞여 보입니다. "
               "아래 스위치를 켜면 '같은 말' 조건이 같은 나라쌍끼리 비교한 결과로 바뀝니다.")
    lang_on = st.toggle("같은 말을 쓰는지도 맞춰서 비교하기", value=False, key="ctrl_language")
    with st.expander("다른 조건도 바꿔 보기 (기본: 나라 크기·거리·대륙 모두 맞춤)"):
        oc = st.columns(3)
        flags = [oc[i].checkbox(CONTROL_LABELS[k], value=True, key=f"ctrl_{k}") for i, k in enumerate(["size", "distance", "region"])]
    row = switch_row(switch, *flags, lang_on)
    other = switch_row(switch, *flags, not lang_on)
    pts = lang["points"].loc[lang["points"]["combo_id"].eq(row["combo_id"])].merge(
        pairs[["source_market", "target_market", "shared_official_language"]], on=["source_market", "target_market"])
    s1, s2 = st.columns(2)
    s1.metric("이주한 사람이 10배 많은 나라쌍이면, 노래는", f"{row['transitions_multiplier_for_10x_migration']:.2f}배 더 이어짐",
              "맞춘 조건: " + row["controls_label"].replace("공용어", "같은 말"), delta_color="off")
    s2.metric("우연일까?", plain_chance(row["qap_two_sided_p"]), "나라 이름을 999번 뒤섞어 비교한 결과", delta_color="off")
    if lang_on:
        st.markdown(f"같은 말까지 맞추니 **{times(other['transitions_multiplier_for_10x_migration'])} → {times(row['transitions_multiplier_for_10x_migration'])}**로 줄었습니다. "
                    "줄어든 만큼이 '같은 말' 덕분이었고, 남은 만큼이 사람이 오가는 것과 함께 움직이는 몫입니다.")
    else:
        st.markdown(f"스위치를 켜 보세요. 같은 말까지 맞추면 **{times(row['transitions_multiplier_for_10x_migration'])} → {times(other['transitions_multiplier_for_10x_migration'])}**로 바뀝니다.")
    g_left, g_right = st.columns([1.6, 1])
    with g_left:
        st.plotly_chart(adjusted_scatter(pts, row["slope_log_log"], lang["point_ranges"], "점 하나 = 나라쌍 하나 · 선이 가파를수록 사람 따라 노래도 감"),
                        width="stretch", key="switch_scatter")
    with g_right:
        st.plotly_chart(ladder_chart(switch, row["combo_id"]), width="stretch", key="switch_ladder")
    st.caption("스위치를 끈 상태에서는 주황 점(같은 말)이 위쪽에 몰려 있어 선이 가팔라 보입니다. 켜면 그 차이가 빠지면서 선이 눕지만, 평평해지지는 않습니다.")
    st.success("➜ 노래가 사람을 따라가는 것처럼 보였던 것의 절반쯤은 '같은 말' 때문이었습니다. 그래도 관계는 남습니다. "
               "그럼 사람이 오가는 것은 언제 중요할까요? ③에서 같은 말 / 다른 말을 나눠 봅니다.")

    # ------------------------------------------------------------------ ③ 발견
    st.divider()
    st.markdown("#### ③ 말이 다를 때는 사람이 다리가 될까?")
    st.caption("나라쌍을 이주한 사람 수에 따라 다섯 묶음으로 나누고, 묶음마다 노래가 보통보다 몇 배 이어졌는지 가운데 값을 이었습니다.")
    band = st.radio("거리를 나눠서 봐도 같을까?", ["전체", "가까움", "중간", "멂"], horizontal=True, key="lang_band")
    st.plotly_chart(language_line_chart(lang["bins"], band), width="stretch", key="lang_line")
    st.caption("흐린 점은 나라쌍이 20개 미만이라 덜 믿을 만한 값입니다.")
    st.markdown(f"- **주황 선(같은 말)**: 사람이 거의 오가지 않아도 노래가 보통보다 2배 안팎 이어집니다. 말이 통하면 사람 없이도 노래가 갑니다.\n"
                f"- **파랑 선(다른 말)**: 사람이 적으면 보통의 0.6배, 많으면 보통만큼(1배)까지 올라갑니다. 말이 다를 때는 사람이 오가는 만큼 노래가 더 건너갑니다.\n"
                f"- 조건을 모두 맞춰 계산하면, 이주가 10배일 때 노래는 다른 말 나라쌍 **{times(mult_diff)}**, 같은 말 나라쌍 **{times(mult_same)}**입니다. 이 차이는 {plain_chance(inter_row['qap_two_sided_p'])}입니다.")
    st.success("➜ 그런데 흔히 '가까운 대륙끼리 노래가 잘 통한다'고 생각합니다. 그것도 사실은 말 때문이었을까요? ④에서 확인합니다.")

    # ------------------------------------------------------------------ ④ 확인
    st.divider()
    st.markdown("#### ④ '같은 대륙'이라서였을까, '같은 말'이라서였을까?")
    st.caption("나라를 대륙별 또는 언어권별로 묶어, 묶음 사이에 사람(왼쪽)과 노래(오른쪽)가 보통보다 얼마나 많이 오갔는지 색으로 봅니다. 빨강 = 보통보다 많음, 파랑 = 적음.")
    hc1, hc2 = st.columns([1.2, 1])
    grouping = hc1.radio("묶는 기준", ["대륙별", "언어권별"], horizontal=True, key="heat_grouping")
    exclude_shared = hc2.toggle("같은 말을 쓰는 나라쌍은 빼고 보기", value=False, key="heat_exclude")
    gkey = "un_region" if grouping.startswith("대륙") else "language_bloc"
    heat = lang["heat"].loc[lang["heat"]["grouping"].eq(gkey) & lang["heat"]["shared_language_pairs_excluded"].eq(exclude_shared)]
    order = heat_order(lookup, gkey)
    h_left, h_right = st.columns(2)
    h_left.plotly_chart(heat_figure(heat, "people", order, "사람 (이주)"), width="stretch", key="heat_people",
                        on_select=make_heat_callback("heat_people"), selection_mode="points")
    h_right.plotly_chart(heat_figure(heat, "songs", order, "노래 (차트)"), width="stretch", key="heat_songs",
                         on_select=make_heat_callback("heat_songs"), selection_mode="points")
    st.caption("칸의 숫자는 '보통보다 몇 배'입니다. 괄호 안은 묶음에 든 나라 수, 흐린 글씨는 나라쌍이 10개 미만인 칸입니다. "
               "언어권은 여러 나라가 함께 쓰는 공식 언어로 묶었고, 그런 언어가 없는 나라(한국·일본 등)는 '기타'입니다.")
    st.markdown("- **대륙별**에서 아메리카→아메리카 노래 칸은 1.8배입니다. 그런데 **같은 말 쌍을 빼면 0.6배로 떨어집니다.** 같은 대륙이라서가 아니라 스페인어를 같이 써서였습니다.\n"
                "- **언어권별**로 바꾸면 같은 언어권끼리(대각선 칸)가 사람·노래 모두 빨갛습니다.")
    cell = st.session_state.get("heat_cell")
    if cell and cell.get("grouping") == gkey:
        scol, tcol = ("source_region", "target_region") if gkey == "un_region" else ("source_language_bloc", "target_language_bloc")
        in_cell = pairs.loc[pairs[scol].eq(cell["source"]) & pairs[tcol].eq(cell["target"])]
        if exclude_shared:
            in_cell = in_cell.loc[in_cell["shared_official_language"].eq(0)]
        st.markdown(f"**고른 칸: {REGION_KO.get(cell['source'], cell['source'])} → {REGION_KO.get(cell['target'], cell['target'])}** · 나라쌍 {len(in_cell)}개 (이어진 노래가 많은 순)")
        st.dataframe(route_table(in_cell.nlargest(15, "chart_transition_tracks")), hide_index=True, width="stretch")
    else:
        st.caption("칸을 누르면 그 칸에 들어 있는 나라쌍 목록이 나옵니다.")
    st.success("➜ 노래가 한 나라씩 건너가는 길에는 말과 사람이 함께 작용했습니다. 마지막으로, 나라의 차트 전체가 닮는 것도 같은 이유일까요? ⑤에서 비교합니다.")

    # ------------------------------------------------------------------ ⑤ 비교
    st.divider()
    st.markdown("#### ⑤ 차트 전체가 닮는 것도 사람 때문일까?")
    st.caption(f"이번에는 순서가 아니라, 같은 달 두 나라 차트에 오른 곡이 얼마나 겹치는지 봅니다 ({TXT_SIMILARITY_SAMPLE}). "
               "한 나라 차트에는 한 달에 보통 320곡 안팎이 오릅니다(매일 바뀌는 Top 200을 한 달 동안 모은 곡). 겹치는 비율은 두 나라 차트 곡을 합친 것 중 양쪽 모두에 있는 곡의 비율입니다.")
    sim_mode = st.radio("전 세계 공통 히트곡", ["포함", "빼고 보기 (한 달에 절반 넘는 나라 차트에 오른 곡 제외)"], horizontal=True, key="similarity_measure")
    outcome = "mean_monthly_jaccard" if sim_mode == "포함" else "mean_monthly_jaccard_ex_global"
    u_left, u_right = st.columns([1, 1.2])
    with u_left:
        med = lang["sim_medians"]
        labels = {("shared_official_language", 1): "같은 말", ("shared_official_language", 0): "다른 말",
                  ("same_un_region", 1): "같은 대륙", ("same_un_region", 0): "다른 대륙"}
        med = med.assign(label=[labels[(g, int(v))] for g, v in zip(med["grouping"], med["value"])])
        sim_all = lang["similarity"]
        shared_counts = [sim_all.loc[(sim_all[g].astype(int) if g == "same_un_region" else sim_all[g]).eq(int(v)), "mean_shared_tracks"].median()
                         for g, v in zip(med["grouping"], med["value"])]
        bar_text = [f"{100 * v:.0f}%<br>한 달 약 {c:.0f}곡" if outcome == "mean_monthly_jaccard" else f"{100 * v:.0f}%"
                    for v, c in zip(med[outcome], shared_counts)]
        fig_med = go.Figure(go.Bar(x=med["label"], y=100 * med[outcome], marker_color=["#D9822B" if v else "#5B7DB1" for v in med["value"]],
                                   text=bar_text, textposition="outside"))
        fig_med.update_layout(title="두 나라 차트에서 겹치는 곡 (보통 값)", yaxis=dict(title="겹치는 곡 비율 (%)", range=[0, 50]), height=380, margin=dict(t=50))
        st.plotly_chart(fig_med, width="stretch", key="sim_medians")
    with u_right:
        lad = lang["sim_ladder"].loc[lang["sim_ladder"]["outcome"].eq(outcome) & lang["sim_ladder"]["step"].le(3)].sort_values("step")
        ladder_names = ["아무것도 안 맞춤", "+ 거리", "+ 대륙", "+ 같은 말"]
        found = lad["qap_two_sided_p"].lt(0.05) & lad["partial_r"].gt(0)
        fig_lad = go.Figure(go.Bar(
            y=ladder_names, x=[1] * len(lad), orientation="h",
            marker_color=["#2B7A9B" if f else "#D5D9DE" for f in found],
            text=["관계 있음" if f else "관계 없음 (우연 수준)" for f in found], textposition="inside", insidetextanchor="middle",
            textfont=dict(color=["white" if f else "#444" for f in found], size=14), hoverinfo="skip"))
        fig_lad.update_layout(title="사람이 많이 오가면 차트도 더 겹칠까? 조건을 하나씩 맞추면", xaxis=dict(visible=False, range=[0, 1]),
                              yaxis=dict(autorange="reversed"), height=380, margin=dict(t=50), bargap=0.25)
        st.plotly_chart(fig_lad, width="stretch", key="sim_ladder")
    st.markdown("같은 말을 쓰는 나라끼리는 한 달에 약 171곡, 다른 말끼리는 약 61곡이 겹칩니다. 반면 사람이 오가는 정도는 거리·대륙·같은 말을 맞추면 차트 겹침과 **관계가 없어집니다.** "
                "사람의 흔적은 차트 전체가 아니라, 곡이 나라를 하나씩 건너가는 길(①–④)에서만 보입니다.")

    sim = lang["similarity"]
    sim_countries = sorted(set(sim["country_a"]) | set(sim["country_b"]))
    v1, v2 = st.columns([1, 1])
    focus = v1.selectbox("나라를 고르면 차트가 많이 겹치는 나라를 보여줍니다", sim_countries,
                         index=sim_countries.index("MX") if "MX" in sim_countries else 0, key="chart_similarity_country", format_func=ko)
    top_n_sim = v2.slider("보여줄 나라 수", 5, 25, 12, key="similarity_top_n")
    top = sim.loc[sim["country_a"].eq(focus) | sim["country_b"].eq(focus)].copy()
    top["other_country"] = np.where(top["country_a"].eq(focus), top["country_b"], top["country_a"])
    top["similarity"] = top[outcome]
    top = top.nlargest(top_n_sim, "similarity")
    st.plotly_chart(similarity_map(top, focus, sim[outcome].max()), width="stretch", key="sim_map")
    st.dataframe(pd.DataFrame({
        "나라": [ko(c) for c in top["other_country"]], "겹치는 비율": (100 * top["similarity"]).round(0).astype(int).astype(str) + "%",
        "한 달 평균 겹친 곡": top["mean_shared_tracks"].round(0).astype(int).astype(str) + "곡",
        f"{ko(focus)} 차트 곡 / 상대 차트 곡": [f"{a:.0f} / {b:.0f}" if ca == focus else f"{b:.0f} / {a:.0f}"
                                     for ca, a, b in zip(top["country_a"], top["mean_tracks_a"], top["mean_tracks_b"])],
        "같은 말?": np.where(top["shared_official_language"].eq(1), "같음", "다름"),
        "같은 대륙?": np.where(top["same_un_region"].astype(bool), "같음", "다름"),
        "거리 (km)": top["geographic_distance_km"].round(0).astype(int),
        "서로 이주한 사람 (추정, 명)": top["bilateral_migration_flow"].round(0).astype(int)}), hide_index=True, width="stretch")
    st.caption("곡 수는 공통 히트곡을 포함한 기준입니다. 차트 곡 수는 한 달 동안 그 나라 차트에 오른 서로 다른 곡 수의 평균입니다.")
    if lang["coverage"] is not None:
        excluded = lang["coverage"].loc[~lang["coverage"]["included_in_pair_analysis"].astype(bool), "country"].tolist()
        st.caption(f"차트가 있던 기간이 6년 중 80%가 안 되는 {len(excluded)}개 나라는 ⑤에서만 빠집니다(예: 한국은 Spotify가 2021년 2월에 들어옴): {', '.join(ko(c) for c in excluded)}")

    # ------------------------------------------------------------------ 덧붙임
    st.divider()
    with st.expander("더 확인한 것: 큰 히트곡만의 이야기일까? 늦게 차트가 생긴 나라 때문은 아닐까?"):
        st.markdown("**큰 히트곡만의 이야기일까?**")
        stream = lang["stream"]
        groups = ["낮음", "중간", "높음"]
        names = {"낮음": "작은 곡", "중간": "중간 곡", "높음": "큰 히트곡"}
        fig_stream = go.Figure()
        for label, color, name in [("기존 통제", "#C9CED6", "나라 크기·거리·대륙 맞춤"), ("기존 통제 + 공용어", "#D9822B", "+ 같은 말까지 맞춤")]:
            sub = stream.loc[stream["controls_label"].eq(label)].set_index("stream_group").loc[groups]
            fig_stream.add_trace(go.Bar(x=[names[g] for g in groups], y=sub["transitions_multiplier_for_10x_migration"] - 1, base=1,
                                        name=name, marker_color=color, text=[times(v) for v in sub["transitions_multiplier_for_10x_migration"]],
                                        textposition="outside"))
        fig_stream.update_layout(barmode="group", title="이주 10배일 때 노래는 몇 배? (곡 크기별)", yaxis=dict(title="몇 배", range=[1, 1.7]),
                                 height=380, margin=dict(t=50), legend=dict(orientation="h", y=1.02, x=0, yanchor="bottom"))
        st.plotly_chart(fig_stream, width="stretch", key="stream_bars")
        totals = stream.loc[stream["controls_label"].eq("기존 통제")].set_index("stream_group")["total_transitions"]
        st.caption(f"{TXT_STREAM} 이어진 곡 수: 작은 곡 {totals['낮음']:,.0f} · 중간 곡 {totals['중간']:,.0f} · 큰 히트곡 {totals['높음']:,.0f}.")

        st.markdown("**늦게 차트가 생긴 나라 때문은 아닐까?**")
        rob = lang["robustness"]
        st.dataframe(pd.DataFrame({
            "어떤 나라로 계산했나": np.where(rob["sample"].str.startswith("70"), "70개 나라 전부", "처음부터 차트가 있던 55개 나라 (첫날 몰린 기록 뺌)"), "맞춘 조건": rob["controls_label"].str.replace("기존 통제", "나라 크기·거리·대륙").str.replace("공용어", "같은 말"),
            "이주 10배 → 노래": rob["transitions_multiplier_for_10x_migration"].map(times), "우연일까?": rob["qap_two_sided_p"].map(plain_chance)}),
            hide_index=True, width="stretch")
        st.caption("해마다 따로 계산해도 2017–2022년 6년 모두 같은 방향의 관계가 나왔습니다. "
                   "예전에 '2017–18년에는 관계가 약했다'처럼 보였던 것은 아직 차트가 없던 나라를 0으로 넣어서 생긴 착시였습니다.")
        st.markdown("**한계**\n" + TXT_LIMITS + "\n- " + TXT_CAUSAL)

    with st.expander("통계를 아는 사람용: 자세한 숫자와 방법"):
        st.markdown(TXT_STATS)
        detail = switch.set_index("combo_id").loc[LADDER_COMBOS].reset_index()
        st.dataframe(pd.DataFrame({"맞춘 조건": detail["controls_label"], "부분 r": detail["partial_r"].map(fmt_r),
                                   "기울기 b": detail["slope_log_log"].round(3), "이주 10배 → 노래": detail["transitions_multiplier_for_10x_migration"].map(times),
                                   "QAP p": detail["qap_two_sided_p"].map(fmt_p)}), hide_index=True, width="stretch")
        st.caption(f"상호작용(이주×공용어): 기울기 다른 말 {inter_row['slope_different_language']:.3f}, 같은 말 {inter_row['slope_shared_language']:.3f}, "
                   f"상호작용 계수 {inter_row['interaction_coefficient']:.3f}, p={fmt_p(inter_row['qap_two_sided_p'])}.")
        sl = lang["sim_ladder"]
        st.dataframe(pd.DataFrame({"차트 겹침": np.where(sl["outcome"].eq("mean_monthly_jaccard"), "공통곡 포함", "공통곡 제외"),
                                   "맞춘 조건": sl["step_label"], "부분 r": sl["partial_r"].map(fmt_r), "QAP p": sl["qap_two_sided_p"].map(fmt_p)}),
                     hide_index=True, width="stretch")
        ann = lang["annual"]
        st.dataframe(pd.DataFrame({"연도": ann["year"], "차트가 있던 나라": ann["markets_with_chart_by_jan1"],
                                   "단순 상관 (70개 전부)": ann["spearman_all70_including_inactive"].map(fmt_r),
                                   "단순 상관 (차트가 있던 나라만)": ann["spearman_active_markets_only"].map(fmt_r),
                                   "부분 r (55개)": ann["partial_r_55_clean"].map(fmt_r),
                                   "부분 r (55개, +공용어)": ann["partial_r_55_clean_with_language"].map(fmt_r)}), hide_index=True, width="stretch")

with tab_ai:
    st.markdown("### AI 사용 및 팀 기여")
    st.info("팀원 모두 아래 윤리 문구를 읽고 서명해 제출물에 포함하세요.")
    st.markdown("> We understand the rules on data and AI use for this project, including following the license and privacy rules of every dataset we used, understanding all of our code, and knowing that presenting AI output as our own work may be academic misconduct. We certify that we have followed all of them. Any violation is our responsibility, and we agree to receive an F in this course if we have not.")
    st.markdown("**AI 활용 요약:** AI는 데이터 정리 코드, 인터랙티브 시각화 코드, 설명 문안 초안을 보조했습니다. 팀은 데이터 정의와 분석 결과를 검토하고 발표 내용을 직접 확인해야 합니다.")
    st.markdown("**팀별 성찰·기여:** 팀원별로 AI가 도운 점, 한계와 배운 점, 직접 수행한 작업을 제출 전에 작성하세요.")


st.divider()
st.caption("Data 1은 곡과 나라별 차트, Data 2는 나라쌍(노래가 이어진 길 4,830쌍, 차트 겹침 1,540쌍)을 봅니다. " + TXT_CAUSAL)
