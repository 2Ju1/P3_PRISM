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

## Starting popularity to persistence research

EDA 2 now points to starting conditions. EDA 3 explicitly asks whether a strong start relates to both later chart activity and country entry, with a compact early-information/outcomes flow. Its method rows explain why day one is a baseline before multi-day persistence can be observed, and why the first-week view is a separate descriptive exploration with a different outcome window. A short next-question panel asks whether persistence adds information beyond the starting point; a link takes the viewer to Longevity & Spread before adjusted RQ analyses. No new causal or predictive claim is introduced, and numerical results are unchanged. Browser verified the transition link and both outcome charts.

## Pair case study removed from the presentation UI

The outcome-selected two-song examples were removed from the main EDA UI because their contrasting outcomes were selected deliberately and do not test the persistence–diffusion relationship. Original datasets, export scripts and rendering helpers remain archived. Longevity & Spread now connects the descriptive comparison to the separately defined new-release RQ cohort with a working navigation link. The full R checks pass, including archived-source integrity checks; browser confirms that the pair controls are absent and the next link opens RQ1–3.

## Current EDA roles: first-week main view

This section supersedes the earlier day-one-centred presentation notes.

1. Coverage is analytical preparation; the chart is shorter, with the existing market/date controls retained.
2. Market differences are analytical preparation. A visible contrast identifies day-one streams and initial market as RQ controls, while chart-share normalisation is contextual EDA only.
3. Descriptive background now fixes the main plots and numeric cards to first-week popularity with days 8–90 outcomes. Day-one popularity and days 2–90 outcomes remain under a separate optional disclosure with independent outputs. There is no window toggle that silently changes the main graphs. Popularity is explicitly distinguished from first-market persistence.
4. The main content now defines the actual RQ input and outcomes using a labelled fictional timeline: days in the first country on days 1–7, count of new countries on days 8–90, and any-new-entry indicator. Countries entered by day 7 are excluded from the future count. The new-release cohort (12,788) and adjusted/prediction sample (11,632) are separated from all-track EDA (34,008). Existing stored first-week diffusion counts (529 versus 12,259) motivate the RQ2 restriction; they describe the full new-release cohort, not the adjusted subset. The 90-day activity-group plots remain in optional earlier-exploration areas and are explicitly not the RQ input.

No existing model or data was recomputed. Tests compare both fixed-window plots directly with stored bin values and check the actual cohort totals and UI definitions. Browser verified both independent windows, preparation/control labels, the fictional RQ timeline, and navigation into the team's unchanged RQ section.

Removed the Earlier exploration: 90-day activity and country reach and Supporting comparison: Mean and median country reach disclosures from the visible Longevity & Spread page at the user's request. The underlying stored data and plot-rendering code are preserved. Browser verified that both disclosures are absent.

## Latest presentation: three-step EDA

This section supersedes earlier four-tab layouts. The visible EDA tabs are Data Check, Starting Conditions and Research Design.

- Data Check: one coverage plot, one missing-observation message; market/date filters and full-data definitions are available in a disclosure.
- Starting Conditions: one fixed raw-stream market comparison, plus the four actual model-control categories. The graph is explicitly a 2017–2018 daily chart summary, not a day-one model result or evidence for every control. Chart-share normalisation and first-week/day-one popularity explorations are separate disclosures. The normalisation output is independent and cannot replace the main raw-stream graph.
- Research Design: first-market days 1–7 → new countries / any new entry on days 8–90; clearly fictional definition example, actual cohort counts and first-week diffusion counts, and three concise RQ questions. Links move through the three stages and into the unchanged RQ UI.

Checks: original and new outputs render; raw-stream and chart-share series match their respective stored values; empty market selections are handled; all existing filters and data remain; browser verified the three tabs, optional explorations and navigation. Protected audio, Data2, shared main-app code and 2,276 original assets remain unchanged. No model refits.

The market selector is now visible directly above the main chart under Comparison of selected markets. Defaults are unchanged; the chart explicitly represents selected markets only. The method disclosure retains the market table and filter-scope explanation.

## Final transition copy refinement

Added a single research question below the Data1 title. Research Design now gives a short new-release rationale (early chart response near release) and the documented release/entry criteria; full entry dates are in the method facts. These use the existing documented selection rules, not a newly reconstructed cohort. The RQ entrance now has one context strip and a closed Design & sample reference, replacing the duplicated full design block.

RQ2 wording now describes a smaller adjusted association in a separate group without days 2–7 diffusion. It no longer asserts that tracks would have spread anyway or interprets the coefficient ratio as causal mediation. The related RQ3 recap is consistent with this interpretation. Estimates, cohorts, controls, model outputs and audio UI/server remain unchanged. Longer Korean explanation and source-verification scope are in a local speaker-notes text file outside the repository; it is not a GitHub upload target.

Findings now repeats the exact input/outcome window in one line: first-market chart days on days 1–7 → new-country entry on days 8–90. The limitations sample label is Descriptive track sample, not EDA tracks, so it does not imply the coverage and market summaries all use the 34,008-track cohort. Latest teammate commit b20261e's chart/audio Data2 bridge is preserved.

## Coverage controls and full-width method tables

Moved market/date controls and clear/reset buttons above the coverage chart so they remain visible without opening the details panel. Input IDs, defaults and reactive scope are unchanged. Renamed the disclosure to Coverage & data details. Expanded the measure-definitions table and Method & market summary to fill the available width, with 18px vertical cell padding and wider line spacing. Narrow screens retain horizontal table scrolling.

Validation: Data1 R checks and protected-scope checks passed. Browser checks confirmed both tables fill their 1,022px desktop containers with 18px/16px cell padding.
