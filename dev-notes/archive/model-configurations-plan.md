# Shared model configurations: implementation plan

Status: implemented on `release-2.1-polish` (December 2026).

## Problem

Model settings were defined five times and the two run paths did not share them.

| Place | What it held |
|---|---|
| `retrospective_parameter_specs()` (R/retrospective.R) | Settings list used only by comparisons |
| `ui/tab_*.R` | Hand-written controls used only by weekly forecasts |
| `server/workflow.R` reset handler | Hard-coded defaults |
| `forecast_setting_ids` (server/workflow.R) | Input ids that mark forecasts out of date |
| `run_*_model()` (server/model_runs.R) | Fallback defaults, and the fit call itself |

Consequences: the standard comparison ignored the Research settings; the two
paths had different names and value types for the same setting; flexGBQR's
boosting rounds and leaves were comparison-only; there was no way to run two
settings of one model in a weekly forecast, or to carry a winning comparison
configuration back into the forecast.

## Goal

One list of **model configurations** (a model plus its settings, with a
name) shared by every part of the app. Each configuration has two ticks:
**Forecast** (include in Generate forecast) and **Compare** (include in
Compare past performance). Users can add any number of configurations per
model, including several at once ("test several values"), and every run path
fits a configuration through the same function.

## Design

### Pure layer: `R/model_configs.R` (unit-tested, no Shiny state)

- `model_catalog()` — single source of truth: per model its label, kind
  (`baseline`, `standard`, `development`, `legacy`), short description, and
  settings. Each setting has `label`, `short` (for summaries), `help`,
  `type`, `default`, `choices` with display names, `min/max/step`, and
  `advanced`. `retrospective_parameter_specs()` now derives from it, so the
  existing validation, saved-comparison loading and widget code keep working.
- `fit_model_config()` — the one place a configuration is fitted. Used by
  weekly forecasts and by `retrospective_model_runners()`.
- Configuration table: tibble `id, model_id, label, params, forecast, compare`.
  - `id` = canonical key of model + validated settings
    (`model_config_key()`), so two configurations can never have identical
    settings and editing settings yields a new id.
  - `default_model_configs()` — one configuration per standard model, both
    ticks on (FourCAT and legacy models excluded).
  - `model_config_auto_label()` — plain model name for default settings,
    otherwise "STArima (K: 5)" from the settings that differ.
  - `model_config_summary()` — readable summary for tables and run status.
  - `model_config_label_problem()` — label rules: unique, not "Ensemble",
    not another model's plain name, baselines keep "Baseline" in the name and
    other models do not (existing code identifies baselines by name).
  - `expand_model_config_grid()` — "test several values": cartesian product
    of chosen values, validated, capped at 24.
  - `add_model_configs()`, `update_model_config()`, `remove_model_config()`.
  - `model_configs_as_run_configs()` — converts to the comparison engine's
    `run_configs` format; `model_configs_from_run_configs()` the reverse
    (opening saved comparisons, including old ones with index-suffixed ids).
  - `align_run_ids_with_result()` — maps current configurations onto the
    run ids of an existing comparison by settings, so adding variants to a
    comparison never refits configurations already scored.
  - `model_configs_to_json()` / `model_configs_from_json()` — versioned
    settings file for sharing a setup.
  - `best_config_per_model()` — lowest relative WIS per model in a
    comparison (pooled over groups, weighted by forecasts scored).

### Shiny layer: `server/model_configs.R`

- `model_configs` reactiveVal shared by Forecast, Compare and Research.
- One table component rendered on Data & run (Forecast tick) and on Compare
  (Compare tick). Row actions (tick, edit, duplicate, remove) are sent with
  `Shiny.setInputValue()` from `www/model-configs.js`, so rows need no
  dynamically created input bindings.
- One editor modal for add/edit, with basic settings, an "advanced" fold,
  "Test several values" mode with a live count, and a name field.
- Save/load settings file; reset to recommended settings.
- Research model tabs show a configuration picker for their model plus
  "Edit settings"; their Run button runs that configuration.

### Weekly forecasts (server/model_runs.R and friends)

- `run_model_config(config)` replaces the eight `run_*_model()` bodies.
  Results go to `rv$model_results[[config id]]`; the model name in the
  output is the configuration's label. Old `run_*_model()` names remain as
  thin wrappers for the Research tabs.
- Generate forecast runs every configuration ticked for Forecast.
- Ensemble default members: every successful non-baseline configuration.
- `combined_results()`, `has_forecasts_in_memory()`, `reset_forecast_state()`,
  plot downloads iterate `rv$model_results`.
- Freshness: model settings leave `forecast_setting_ids`; instead a forecast
  is current only if each stored result's configuration still exists with the
  same id and label. Unticking a configuration does not invalidate others;
  editing one does.

### Comparisons (server/retrospective.R, server/comparison_jobs.R)

- `retrospective$configs` becomes the reactive `comparison_run_configs()` —
  configurations ticked for Compare. Regular Baseline is always added as the
  reference in the standard comparison.
- Multiple configurations per model work in the standard comparison too;
  Research options keep incremental runs, saved folders, reference choice,
  INFLAenza files and FourCAT.
- Opening a saved comparison merges its configurations into the shared list
  (ticked for Compare only).
- New action under the score table: **Forecast with the best configuration
  of each model** — ticks those for Forecast.

## Tests

- `tests/testthat/test-model-configs.R`: catalog consistency with the
  fitters' formals and the legacy specs; defaults; keys; labels and label
  rules; grid expansion and cap; JSON round trip and bad files; run-config
  conversion both ways and legacy ids; run-id alignment; best-per-model with
  and without groups; `fit_model_config()` producing forecasts for every
  standard model on the example data; widget construction for every setting.
- `tests/workflow-smoke.R` (testServer): Generate forecast runs exactly the
  ticked configurations; two STArima variants produce two labelled
  forecasts; editing a configuration marks forecasts out of date; the
  comparison uses the same configurations; best-per-model ticks forecast;
  saved-settings round trip through the server.
- Full suite (`Rscript run_tests.R`) and smoke test must pass; the app must
  start and the flows must work in a browser.

## Out of scope (recorded as follow-ups)

- Per-configuration ensemble membership and weights.
- Cost/run-time estimates per configuration from past fits.
- Hub-style multi-model export naming rules beyond the existing safe names.
