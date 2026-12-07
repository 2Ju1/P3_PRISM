# Data1 EDA and Findings — English UI update

## Scope

The Research Overview tab is hidden from the Shiny UI. Its original narrative, source functions and stored assets remain available in the repository. EDA is now the default Data1 page.

The visible Data1 pages are **EDA / RQ1 · RQ2 · RQ3 / Audio Features / Research Findings**. Only EDA and Findings are translated in this change. The original RQ UI, Audio Features UI, other top-level tabs and Streamlit implementation remain unchanged.

## English content

- EDA subpages: Data Coverage, Market Differences, Early Popularity, Longevity & Spread.
- Translated questions, diagrams, filter labels, date-picker locale, error/empty states, table headings, country display names, chart titles, axes, legends and hover text.
- The actual two-track comparison, entry-day slider, two maps and cumulative-country curve remain in EDA. Country codes and entry-day calculations are unchanged.
- Research Findings includes the same three model/evaluation figures, summary cards, detailed findings, audio-result summary, limitations and transition to Data2 in English.
- The raw Korean copy is preserved. English copy and country labels live in `shiny/data1_en.json`; scoped helpers live in `shiny/data1_english.R`.
- EDA's mean/median reconstruction uses a separate English-labelled output (`d1r_recon`). The original `d1w_recon` output and all RQ/audio helpers are retained unchanged.

The conclusion wording follows the stored estimates: the adjusted association remains positive and is smaller in the separate no-early-diffusion subgroup. It does not claim that adjustment itself reduced the estimate, because the stored adjusted coefficient is larger than the unadjusted one. No estimates, confidence intervals, models or samples were changed.

## Preserved behaviour

Country/date filters affect coverage only. Market/popularity filters affect the saved market aggregates only. The early-window selector uses the same future windows and numeric values (day one → days 2–90; first week → days 8–90). EDA selections do not refit the stored models. Global remains excluded from country counts.

The Findings audio summary is a translation of existing results; the audio analysis code, filters and stored results are unchanged.

## Verification

- `Rscript tests/check_data1.R` passed: no Overview tab; translated static panes and dynamic chart/table labels contain no Korean; country display labels are English; filter empty states and day-one/first-week paths work; original mean/median, coefficients, AUC and confidence-interval inputs remain unchanged. Existing RQ/audio output tests are retained.
- `Rscript tests/check_shiny_theme.R` passed: the actual integrated UI retains its control values and all IDs across the visual adapter, with no duplicates.
- `python tests/check_data1_scope.py` passed: current-master protected modules and 2,274 existing analysis assets are unchanged. The baseline was advanced to `c345d9c` to include the team's latest audio translation and PCA cache changes.
- Chrome: opened all four EDA subpages and Findings; tested clear/restore markets, chart-stream-share selection and first-week selection. Checked the pair-comparison heading, Findings cards and detailed findings expander. The original white/green UI remains.

The earlier Overview/P1 content remains in source but is not mounted in the current Shiny UI. Existing Streamlit asset comparisons remain valid because the English asset is outside the shared `data1_research` directory.

## Changed files

- `shiny/data1_research.R`: four-tab composition, English EDA/Findings rendering and labels.
- `shiny/data1_english.R`: scoped English diagrams, model-chart labels and Findings composition.
- `shiny/data1_en.json`: English narrative and country display labels.
- `shiny/manifest.json`: new-file entries and checksums.
- `tests/check_data1.R`, `tests/check_data1_scope.py` and logs: current structure, translation and protected-code checks.
- This document and `DATA1_STORYLINE_UPDATE.md`: current scope and validation.
