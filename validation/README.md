# Model validation suite

Run before each release to check that every model still produces sensible, well-calibrated forecasts on real data, and that the ensemble beats the baseline. It uses the app's own model code (`retrospective_model_runners()` in `R/retrospective.R`), so it tests exactly what users run.

```bash
Rscript validation/fetch_data.R            # download / refresh data (cached in validation/data/raw)
Rscript validation/run_suite.R --plan      # list jobs
Rscript validation/run_suite.R --pilot     # 2 forecast dates per job, a few minutes
Rscript validation/run_suite.R --workers 28   # full run; rerun to resume
Rscript validation/summarize.R             # -> validation/results/full/report.html
```

## What is run

| Data | Locations | Forecast dates | Training data |
|---|---|---|---|
| US NHSN hospital admissions: influenza, COVID-19, RSV | National; states, DC, PR and territories (GU, VI, AS, MP) in 10 HHS-region jobs | Every Saturday, 2024-10-05 to 2026-09-26 (2024-25 and 2025-26 seasons) | As published on the Wednesday before each date (hub `as_of` snapshots); territories and dates before the first snapshot use final data |
| WHO FluNet influenza positives | Southern temperate: AUS, CHL, ARG, PRY, ZAF, URY. Tropical: SGP, BRA, COL, PER, THA. Northern: FRA | Weekly, 2025 and 2026 southern seasons (France: 2024-25 and 2025-26 winters) | Final data with the latest week dropped |
| WHO FluID SARI cases | CHL, ARG, PRY, ZAF, BRA, COL | as above | as above |

Models: Regular, Opt and Seasonal Baselines, INFLAenza, Copycat, flexGBQR (Quick), STArima, Spline Copycat (legacy) and FourCAT, plus a median ensemble of the standard models (INFLAenza, Copycat, flexGBQR, STArima), as in the app's **Generate forecast**. Horizons 0–3 weeks after the reference date.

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

- NHSN reporting was voluntary May–Oct 2024 (counts biased low); RSV is only reliable from the 2024-25 season, so RSV models have little history and some models (Spline Copycat) cannot run early on.
- WHO data have no published snapshots, so later revisions are not reflected; dropping the latest week only approximates reporting delay.
- Small territories and countries (AS, MP, VI, URY, ZAF FluNet) have many zero or near-zero weeks, where relative WIS is noisy.
