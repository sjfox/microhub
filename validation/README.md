# Model validation suite

Run before each release to check that every model still produces sensible, well-calibrated forecasts on real data, and that the ensemble beats the baseline. It uses the app's own model code (`retrospective_model_runners()` in `R/retrospective.R`), so it tests exactly what users run.

```bash
Rscript validation/fetch_data.R            # download / refresh data (cached in validation/data/raw)
Rscript validation/run_suite.R --plan      # list jobs
Rscript validation/run_suite.R --pilot     # 2 forecast dates per job, a few minutes
Rscript validation/run_suite.R --workers 20   # full run; rerun to resume (US workers use up to ~5 GB each)
Rscript validation/summarize.R             # -> validation/results/full/report.html
Rscript validation/plot_series.R           # -> validation/results/full/plots/*.png
```

**Training period.** By default every model trains only on data from 1 March 2022, leaving out pre-pandemic and pandemic years; COVID-19 jobs (`--train-start-except`, default `covid`) keep all history, and scoring always uses the full data. A December 2026 comparison found this as accurate as all history or better for the ensemble and every model except Copycat (2% worse) (`results/compare_all_history_vs_from_2022/`). It applies to validation runs only; the app trains on whatever data the user loads. `--train-start DATE` changes the date and `--train-start all` uses all history. `--starima-variants` also runs alternative STArima structures from `starima_variants.R` (the STL model released in 2.1.0, and STArima with K chosen by AICc), scored but not ensembled. `compare_runs.R` puts two runs side by side:

```bash
Rscript validation/run_suite.R --run all_history --train-start all --starima-variants --workers 16
Rscript validation/run_suite.R --run from_2022 --starima-variants --workers 16
Rscript validation/compare_runs.R --a all_history --b from_2022   # -> results/compare_all_history_vs_from_2022/
```

Every model runs through the app's standard retrospective pipeline (`run_retrospective_forecasts()`) on the final data, so the suite tests exactly what **Compare past performance** does. Each job's forecast dates are split into chunks (`--chunk`, default 8) that run in parallel; forecast dates are independent, so this gives the same results as one run.

## What is run

| Data | Locations | Forecast dates | Training data |
|---|---|---|---|
| US NHSN hospital admissions: influenza, COVID-19, RSV | One dataset per disease: national, 50 states, DC and PR (53 locations) | Every Saturday in season. Influenza: 2024-25 and 2025-26 seasons. RSV: 2025-26 season only. COVID-19: year-round, 2024-10-05 to 2026-09-26 | Final data before each forecast date |
| WHO FluNet influenza positives | Southern temperate: AUS, CHL, ARG, PRY, ZAF, URY. Tropical: SGP, BRA, COL, PER, THA. Northern: FRA | Weekly in season: 2025 and 2026 southern seasons; tropics year-round, 2025-03-02 to 2026-11-15; France 2024-25 and 2025-26 winters | Final data with the latest week dropped |
| WHO FluID SARI cases | CHL, ARG, PRY, ZAF (southern season), BRA, COL (year-round) | as above | as above |

Forecasts are only scored within each place's respiratory season (MMWR weeks of the reference date):

| Region | Season | Dates |
|---|---|---|
| Northern temperate (US influenza and RSV, France) | weeks 40–20 | early October to mid-May (CDC's influenza season) |
| Southern temperate | weeks 14–46 | early April to mid-November (the northern window shifted half a year) |
| Tropical, and US COVID-19 | year-round | no consistent season |

Models: Regular, Optimal and Seasonal Baselines, INFLAenza, Copycat, flexGBQR (Quick), STArima and FourCAT, plus a median ensemble of the standard models (INFLAenza, Copycat, flexGBQR, STArima), as in the app's **Generate forecast**. Horizons 0–3 weeks after the reference date.

## Release checks (in `checks.csv` and the report)

| Check | Pass | Warn |
|---|---|---|
| runs: forecasts produced for this share of dates | ≥ 95% | ≥ 80% |
| valid_output: 23 increasing, non-negative quantiles | always | < 1% non-monotone |
| dates_labelled: target week = reference date + horizon, horizons 0–3 present | always | – |
| beats_baseline: relative WIS vs Regular Baseline | ≤ 1.0 | ≤ 1.1 |
| coverage95 | 0.80–0.99 | ≥ 0.65 |
| coverage50 | 0.35–0.65 | 0.20–0.80 |
| ensemble_ok: ensemble relative WIS < 1 and ≤ median member | yes | ≤ 1.05 |

Scores use the latest available data as truth. WIS is computed from the quantiles (2 × mean pinball loss); relative WIS is the ratio of summed WIS to the Regular Baseline's on the same forecasts.

## Caveats

- All training data are final (revised) values, so scores are somewhat optimistic compared with real-time forecasting. The hubs' `as_of` snapshots are still downloaded (`us_*_vintages.csv.gz`) but not used: they have gaps of weeks to months (e.g. Oct–Nov 2024 for flu, Oct–Nov 2025 for all three diseases).
- NHSN reporting was voluntary May–Oct 2024 (counts biased low); RSV data start in late 2023 and are only reliable from the 2024-25 season, so RSV is scored on the 2025-26 season only, when every model has more than a year of history (before Dec 2024, Copycat could not run at all).
- WHO data have no published snapshots; dropping the latest week only approximates reporting delay.
- The small US territories (GU, VI, AS, MP) are not included. Small countries (URY, ZAF FluNet) have many near-zero weeks, where relative WIS is noisy.
