"""Data 2 '곡 하나 따라가기'에 쓸 곡들의 나라별 첫 진입일을 작은 CSV로 뽑는다.

새 계산은 없다. 나라별 첫 진입 파일(22MB)에서 곡을 골라 낸다.
- 차트가 2017-01-01보다 늦게 생긴 나라는 차트 첫날 기록을 뺀다 (그날 올라 있던 곡이 모두 '첫 진입'으로 찍히기 때문).
- 2017년 1월 기록은 관측 시작과 겹치므로 2017-02-01 이후 시작한 곡만 쓴다.
- 고르는 규칙: 첫날 한 나라에서만 시작 · 120일 안에 15개 나라 이상 · 들어간 나라의 절반 이상이 7일째 이후 (몇 주에 걸쳐 퍼짐)
  → 통과한 곡 중 무작위 20곡 (seed 1208). 앱의 첫 장면(Bruno)과 마지막 장면(Jugaste y Sufrí)은 따로 넣는다.
실행: 데이터 폴더(P3_PRISM의 상위 폴더)에서  python3 P3_PRISM/build/build_data2_journeys.py
"""
import pandas as pd

ENTRIES = "PRISM_Project2_deploy/analysis_data/02_derived/migration_network/track_country_first_entries_2017_2022.csv"
NAMES = "analysis_data/01_raw/songs.csv"
LOOKUP = "P3_PRISM/shiny/analysis_data/02_derived/migration_network/language_analysis/market_language_lookup.csv"
OUT = "P3_PRISM/shiny/data2/song_journeys.csv"
# 곡 언어를 직접 확인한 두 곡 (나머지 곡은 출발 나라의 공용어를 곡 언어로 본다)
FIXED = {"spotify:track:5QKk5N5xJQGsWMhPM80Kfv": ("No se habla de Bruno", "Encanto 스페인어판", "es", "hook"),
         "spotify:track:3NqBxTOMCJ3zW9CIP51td4": ("Jugaste y Sufrí", "Eslabon Armado, DannyLux", "es", "ending")}

m = pd.read_csv(LOOKUP, parse_dates=["chart_start_date"])
off = dict(zip(m.market, m.official_languages.str.split()))
e = pd.read_csv(ENTRIES, parse_dates=["first_chart_date_in_window"]).merge(m[["market", "chart_start_date"]], left_on="country", right_on="market")
e = e[(e.first_chart_date_in_window > e.chart_start_date) & (e.first_chart_date_in_window >= pd.Timestamp("2017-02-01"))]
e["day"] = (e.first_chart_date_in_window - e.groupby("track_uri").first_chart_date_in_window.transform("min")).dt.days

s = e.groupby("track_uri").agg(n0=("day", lambda d: (d == 0).sum()), n120=("day", lambda d: (d <= 120).sum()), d50=("day", "median"))
names = pd.read_csv(NAMES, usecols=["track_uri", "track_name", "artist_names"]).drop_duplicates("track_uri").set_index("track_uri")
s = s.join(names, how="inner")
s = s[(s.n0 == 1) & (s.n120 >= 15) & (s.d50 >= 7) & ~s.index.isin(FIXED.keys())]
s = s.drop_duplicates("track_name")
print("규칙을 통과한 곡", len(s))
s = s.sample(20, random_state=1208).sort_values("n120", ascending=False)  # 손으로 고르지 않도록 무작위 20곡 (seed 고정)

rows = []
pick = [(u, *FIXED[u]) for u in FIXED] + [(u, r.track_name, r.artist_names.replace("|", ", "), None, "more") for u, r in s.iterrows()]
for uri, title, artist, lang, role in pick:
    d = e[(e.track_uri == uri) & (e.day <= 120)].sort_values("day")
    origin = d.country.iloc[0]
    langs = [lang] if lang else off[origin]
    for _, r in d.iterrows():
        rows.append(dict(role=role, title=title, artist=artist, song_lang=" ".join(langs), country=r.country, date=r.first_chart_date_in_window.date(),
                         day=r.day, speaks=int(bool(set(langs) & set(off[r.country])))))
out = pd.DataFrame(rows)
out.to_csv(OUT, index=False)
print("saved", OUT, len(out), "rows,", out.title.nunique(), "songs")
print(out.groupby(["role", "title"], sort=False).agg(origin=("country", "first"), n=("country", "size")).to_string())
