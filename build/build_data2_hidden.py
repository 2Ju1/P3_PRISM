"""Data 2 ④ '이주민 길로 넘어가는 건 그 나라 노래일까?' 자료를 만든다.

데이터 폴더(P3_PRISM의 상위 폴더)에서 실행:  python3 -I P3_PRISM/build/build_data2_hidden.py  (약 2분)

곡이 넘어갔다(A→B) = 한 곡이 A나라 차트에 오른 다음 '처음 오름' 날에 B나라 차트에 처음 올랐다 (앱 전체와 같은 정의).
차트 시작일 기록과 2017-01-01 기록은 뺀다 (analyze_migration_language_transitions.py의 remove_left_censoring과 같은 규칙).
그 나라 노래(home) = 맨 처음 한 나라에서만 차트에 오른 곡이 그 나라에서 출발한 경우.

출력
  pair_home.csv     모든 방향 나라쌍: obs_c(넘어간 곡 수), home_c(그중 출발 나라 노래 수)
  hidden_routes.csv 공용어 다름 + 이주민 수 상위 40% + 보정 전이 20곡 이상 + 곡이 예상의 MIN_LOW배 이상인 길
                    ratio = 앱 값, ratio_c = 보정 값, low = 둘 중 작은 값 (앱 슬라이더 기준),
                    home_share = home_c / obs_c, examples = 그 길을 탄 그 나라 노래 중 많이 퍼진 3곡
"""
import pandas as pd

ENTRIES = "PRISM_Project2_deploy/analysis_data/02_derived/migration_network/track_country_first_entries_2017_2022.csv"
NAMES = "analysis_data/01_raw/songs.csv"
LANG = "P3_PRISM/shiny/analysis_data/02_derived/migration_network/language_analysis/"
OUT = "P3_PRISM/shiny/data2/"
MIN_LOW = 2.0

m = pd.read_csv(LANG + "market_language_lookup.csv")
raw = pd.read_csv(ENTRIES)
raw = raw[raw.country.isin(set(m.market))]
first = raw.groupby("track_uri").first_chart_date_in_window.transform("min")
cen = raw[first > "2017-01-01"]
cen = cen[cen.first_chart_date_in_window != cen.country.map(dict(zip(m.market, m.chart_start_date.str[:10])))]

tot, home, home_tracks = {}, {}, {}
for uri, g in cen.groupby("track_uri", sort=False):
    w = list(g.groupby("first_chart_date_in_window")["country"].apply(list))
    solo = w[0][0] if len(w[0]) == 1 else None
    for prev, nxt in zip(w[:-1], w[1:]):
        for s in prev:
            for t in nxt:
                tot[(s, t)] = tot.get((s, t), 0) + 1
                if s == solo:
                    home[(s, t)] = home.get((s, t), 0) + 1
                    home_tracks.setdefault((s, t), []).append(uri)

pairs = pd.read_csv(LANG + "language_pair_features.csv")
keys = list(zip(pairs.source_market, pairs.target_market))
pairs["obs_c"] = [tot.get(k, 0) for k in keys]
pairs["home_c"] = [home.get(k, 0) for k in keys]

out_c = pairs.groupby("source_market").obs_c.sum(); in_c = pairs.groupby("target_market").obs_c.sum()
pairs["ratio_c"] = pairs.obs_c / (pairs.source_market.map(out_c) * pairs.target_market.map(in_c) / pairs.obs_c.sum())
pairs["low"] = pairs[["observed_expected_ratio", "ratio_c"]].min(axis=1)
r = pairs[(pairs.shared_official_language == 0) & (pairs.migration_quintile >= 4) & (pairs.obs_c >= 20) & (pairs.low >= MIN_LOW)].copy()
r = r.rename(columns={"source_market": "source", "target_market": "target", "observed_expected_ratio": "ratio",
                      "chart_transition_tracks": "obs", "migration_flow_estimate": "migration"})
r["home_share"] = r.home_c / r.obs_c

# 예시 곡: 그 길을 탄 그 나라 노래 중 많이 퍼진 순 3곡
spread = raw.groupby("track_uri").country.nunique()
names = pd.read_csv(NAMES, usecols=["track_uri", "track_name", "artist_names"]).drop_duplicates("track_uri").set_index("track_uri")
def examples(s, t):
    u = sorted(set(home_tracks.get((s, t), [])), key=lambda x: -spread.get(x, 0))
    u = [x for x in u if x in names.index][:3]
    return " | ".join(f"{names.track_name[x]} — {names.artist_names[x].split('|')[0]}" for x in u)
r["examples"] = [examples(s, t) for s, t in zip(r.source, r.target)]
# 모든 나라쌍: 넘어간 곡 수, 먼저 뜬 곡 수, 먼저 뜬 곡 예시 2곡 (앱 ④ 칸 클릭용)
pairs["examples"] = [examples(s, t).split(" | ")[:2] if h else [] for s, t, h in zip(pairs.source_market, pairs.target_market, pairs.home_c)]
pairs["examples"] = pairs.examples.str.join(" | ")
pairs[["source_market", "target_market", "obs_c", "home_c", "examples"]].to_csv(OUT + "pair_home.csv", index=False)
r = r.sort_values("low", ascending=False)
r[["source", "target", "migration", "obs", "ratio", "obs_c", "ratio_c", "low", "home_c", "home_share", "examples",
   "source_official_languages", "target_official_languages"]].round(3).to_csv(OUT + "hidden_routes.csv", index=False)

print("pairs", len(pairs), "home share", round(pairs.home_c.sum() / pairs.obs_c.sum(), 3))
print("routes", len(r), "(low >= 2.5:", int((r.low >= 2.5).sum()), ")")
print(r[r.low >= 2.5][["source", "target", "low", "obs_c", "home_share", "examples"]].round(2).to_string())
