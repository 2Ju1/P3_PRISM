# Data1 EDA: focus and reading order

The EDA prepares the question tested in RQ1–3: does first-week chart persistence provide information about later diffusion beyond starting conditions? It describes the data and patterns; it does not establish causal effects.

| Page | Main point | Visible evidence | Expandable material |
| --- | --- | --- | --- |
| Data Coverage | Missing chart observations must not be counted as absence | Daily entries by selected market | Observed/present/absent diagram, sample counts and filter method |
| Market Differences | Absolute streams depend on the market | One comparison with streams/share switch | Market table and relation to RQ1 controls |
| Early Popularity | Longer activity and wider reach need separate comparison | Two aligned outcome charts | Timeline, sample and descriptive method |
| Longevity & Spread | Total country reach differs from later new-country entry | Total versus days 8–90 reach | Definitions, mean/median comparison, two-song maps and curves |

Each page now has one question/title, one short introduction, the main visual comparison and one message. Detailed explanations are closed initially. All existing outputs, controls and analysis assets remain available. The two-song comparison is still in EDA, as an expandable case study.

The early-popularity message is computed from the selected day-one or first-week bins: mean future active days in the highest/lowest rank bins and the bin with highest mean future country reach. It is not a causal or individual-level prediction.

## Preserved team work

Based on master bb6c6f1, including luna2725's RQ1–3 English translation and earlier Findings text reductions. RQ/audio code, Findings composition, Data2, Streamlit, models and stored data are unchanged by this EDA update.

## Verification

R Data1 render/filter/values checks passed, including dynamic summaries for both early windows. Scope checks preserve protected modules and 2,274 assets. Desktop browser: all four EDA pages render, first-week selection updates the summary, and the two-song disclosure opens with its controls/maps/curve. Shared theme preservation check passed. No new model fits.

## Detail layout update

Removed the introductory Before testing persistence and diffusion route. EDA titles now use 1., 2., 3., 4. notation. All four methodology disclosures use labeled rows instead of paragraphs; case-study notes and the duration example also use short fact rows. Existing calculations and controls are unchanged. Integrated the team's RQ3 label update from 6a1c1e2. R render/filter/numerical checks and protected-file checks pass; browser verified all four disclosure areas. Finding 4 is unchanged.

Early Popularity summary now uses two aligned cards: later active days (highest versus lowest rank bin) and peak mean new-country entry (with its rank bin). Both values and the follow-up-window label update with the day-one/first-week selection. Browser verified both selections.

## Longevity spacing and pair explorer

Variable explanation labels now use colons (M1:, M90:, After day 1:, Days 8–90:). Definition rows use 18×20px padding and 1.9 line height; sections and supporting tables have larger vertical gaps. The supporting bar chart is 470px high, with increased title/axis/legend margins and headroom above values.

The original build script hard-coded two pairs. The original all-track first_markets.rds contains additional histories. Its packaged-song records were verified to match the existing map-entry data exactly. Six new examples were selected: same initial country, starting-rank gap at most 10, later-active-day gap at most 15, both active at least 60 days on days 2–90, one track entering at least 10 additional countries and the other entering none. Candidates are ordered by country reach, then rank gap and ID; one pair per country and no reused tracks. The original two pairs remain first; their criteria are not retroactively changed. These are deliberately contrasting examples, not representative samples or causal matches.

New assets live in shiny/data1_pair_explorer; original RDS assets are untouched. build/export_data1_pairs.R rebuilds them from a supplied first_markets.rds. The map UI now shows eight pairs plus starting-rank/activity/reach comparison values. Browser checked the new Mine comparison and supporting chart spacing. Automated checks cover all eight map outputs, source record counts, matching criteria and original cases. Finding 4 and other teams' code/data remain unchanged.

Both supporting charts now place headings and wrapping legends outside Plotly. Internal legends and titles are disabled; axes have independent standoff and margins. The pair curve uses solid/dashed lines, with an external dynamic song legend. Browser screenshots verify both layouts without overlapping text. Chart values and pairs are unchanged.
