# MicroHub usability priorities

Reviewed October 13, 2026. Scope: all current navigation panels, shared UI helpers, upload and validation flows, model execution, ensembling/export, retrospective setup/scoring/persistence, recent commit history, and installation/desktop entry points. The app was launched locally and its Home, Data, and Retrospective empty states inspected. Model fits, completed-result screens, and statistical performance were not benchmarked; behavior findings below are based on code inspection unless stated otherwise.

## Product direction

Make the default experience serve a public health practitioner producing a weekly forecast. Preserve research capabilities behind an explicit Research area. The most valuable simplification is reducing the number of decisions needed to finish a task, rather than deleting forecasting algorithms.

Suggested primary navigation: **Forecast | Compare past performance | Research | Help**. Within Forecast: **Data → Run → Results & export**. Model names belong in result comparisons and optional settings, rather than being the primary navigation structure.

## Ordered backlog

Effort is relative: small = local UI/copy work; medium = coordinated UI and state changes; large = execution or persistence redesign. Priority reflects user confusion, reach, and trust, not statistical model quality.

### 1. Make every run match the configuration the user sees

**Priority: immediate. Effort: medium. Change behavior.**

Uploading a neighbor graph selects spatial structure on the INFLAenza tab; uploading seasonal groups selects grouped seasonality (`server/data_upload.R`, approximately lines 225–280). But the Data page's batch runner explicitly supplies exchangeable structure and shared seasonality from `default_model_settings()` (`server/model_runs.R`, lines 11 and 811 onward). The same dataset can therefore produce different models depending on which Run button is used. The batch help does mention defaults, but this still requires users to understand two configuration systems. Copycat also has a mixture of explicitly supplied batch defaults and settings inherited through runner arguments.

Use one effective configuration for individual and batch execution. Show a compact settings summary and a deliberate Reset to defaults action. Uploading an optional file should visibly explain whether and how it is used by the next run.

Also attach a configuration snapshot to each completed result. The regular forecasting flow stores forecasts but has no equivalent of the retrospective stale-result tracking when shared settings change (`server/init.R`; `server/retrospective.R`). In particular, `combined_results()` reformats stored values using the current data type (`server/download.R`), rather than a type stored with the run. Keep completed outputs tied to their original setup; mark them outdated when inputs change and require a rerun before treating them as current. Rebuilding a member should likewise mark its ensemble outdated.

Acceptance: changing date, horizon, type, or model settings cannot leave an apparently current export from an older setup; both Run entry points resolve to identical settings. Test these transitions before redesigning navigation.

### 2. Restore one short weekly forecasting workflow

**Priority: immediate. Effort: medium. Consolidate.**

There are eight top-level navigation entries, and the Data page offers eleven run selections including Ensemble and three development models (`app.R`, `R/utils.R`, `ui/tab_data.R`). The live screen shows a long scrolling controls panel and empty chart panels; the Run action and template are below the initial viewport. Home describes tasks without providing task buttons (`ui/tab_home.R`).

Provide Upload data, Review setup, Generate forecast, and Results & export as one connected flow. Put the template and a bundled example beside Upload. Use the existing standard model set initially; offer Customize models as a collapsed option. Lead results with the combined forecast, its actual members, and any failures; let users compare individual models on that same page. Do not select a smaller model set based on UI preference alone.

Acceptance: a new user can reach a forecast and CSV without opening a model-specific tab, choosing an ensemble algorithm, or reading methodology. Primary actions remain easy to find on a laptop display.

### 3. Move INFLAenza's experimental controls into Research

**Priority: immediate. Effort: small to medium. Hide from ordinary use; retain engine.**

The INFLAenza interface exposes uncertainty presets, group structure variants, seasonal structure, and population use (`ui/tab_inlaenza.R`). Its neighbor and seasonal-group files also occupy the shared Data page. The retrospective parameter editor exposes internal values such as `exchangeable_main` and `besagproper` (`R/retrospective.R`).

Keep the established exchangeable/shared setup as the ordinary default pending model validation. Move graph upload, seasonal-group upload, per-group curves, iid/shared-trend alternatives, and especially the two main-trend comparison variants to Research. Present population adjustment as a clearly stated data-dependent setting. Retain a visible summary of the actual configuration.

Remove Default/Smaller/Tiny uncertainty choices from the ordinary UI. These alter a model prior and trend behavior; they are not simply display preferences (`www/content/modal-forecast-uncertainty.md`). Researchers may retain the setting with an explanation of its statistical meaning.

Keep proportion support and Beta boundary handling in the engine. Those can improve supported use cases without adding routine user decisions. Do not infer that an algorithm should be deleted because its controls are difficult to explain.

Acceptance: a routine INFLAenza run requires no knowledge of covariance structures, graph files, priors, or seasonal grouping files.

### 4. Split simple historical evaluation from experiments

**Priority: next. Effort: medium to large. Separate workflows.**

The Retrospective page combines a separate upload, date range, model selection, parameter combinations, two kinds of labels, prior-run loading, incremental extension, optional model files, ensemble customization, and several score views (`ui/tab_retrospective.R`, `server/retrospective.R`). Advanced Setup already hides some configuration controls, but the surrounding workflow still assumes research expertise.

Make Compare past performance accept the current dataset by default, with an explicit option to use another file. Ask for the date range and models, then run one saved configuration per model plus a fixed comparison baseline. Put configuration combinations, multi-dataset groups, per-group overrides, and incremental experiment editing in Research. Preserve the separate dataset option and saved-run engine; remove their mandatory presence from the simple path.

Automatically name basic runs from dataset and dates. Replace Session Name versus Run Label with optional experiment name and configuration name only where both are actually needed. Hide result-only sections until results exist. Use a useful empty state that says what to do next.

Acceptance: a basic comparison requires no labels, combination table, filesystem navigation, or understanding of retrospective_group versus target_group.

### 5. Make historical results answer a clear question

**Priority: next. Effort: medium. Simplify presentation.**

Current summaries expose WIS, relative WIS, log WIS, relative log WIS, two coverage levels, and target counts (`server/retrospective.R`, around line 2468). The page also includes Further Specification above the detailed results, and grouped runs can resolve different scoring references after failures.

Lead with one comparison table: model, relative WIS against a named baseline, interval coverage, and number of evaluated forecasts. Explain that lower relative WIS is better and that 1 equals the baseline. Retain all metrics and subgroup/date breakdowns behind Details. Preserve matched-target scoring and make differences in evaluated targets visible before declaring a best performer. If the chosen baseline is unavailable, show that limitation plainly rather than presenting a changed comparator as equivalent.

Keep the existing warning that finalized-data backtests are not archived real-time evaluations. Keep uncertainty and coverage visible. Simplification must not imply that the lowest score establishes the best future model.

Acceptance: a reader can identify the reference, understand the score direction, and see incomplete comparisons without opening help.

### 6. Make ensembles automatic and customization optional

**Priority: next. Effort: medium. Consolidate.**

The batch runner already builds a median ensemble, but the separate Ensemble page foregrounds three algorithms, member selection, external uploads, and another Run action (`ui/tab_ensemble.R`, `server/model_runs.R`).

Make the combined forecast the main result. Show which compatible models actually contributed. Keep median as the current default without claiming statistical superiority. Move alternative combination methods, external forecasts, and manual membership to Customize ensemble. Distinguish partial success from a fully successful run.

The current batch-clearing function clears standard outputs but retains development/external forecasts, while ensemble membership is drawn from combined results. Review this so “this run's ensemble” cannot unexpectedly include retained outputs from a different setup.

Acceptance: users get an ensemble without a second workflow; its provenance is inspectable and consistent with the displayed run.

### 7. Remove development models from ordinary selectors

**Priority: immediate quick win. Effort: small. Hide; defer deletion.**

CalCopycat, parGBQR, and FourCAT appear alongside standard choices on both Data and Retrospective; Select All includes them. Merely ordering them last does not explain their status (`R/utils.R`, `R/retrospective.R`).

Offer them only in Research, with experimental status and dependency readiness shown before running. Move Development out of the primary weekly navigation. Collapse the three baselines into a benchmark section rather than three destinations. Retain their implementations for evaluation.

FourCAT is a candidate for an optional installation component because of its Python/runtime burden; actual removal should depend on usage, performance, and maintenance evidence, which this review did not collect.

### 8. Simplify setup language and downloads

**Priority: next, with several quick wins. Effort: small to medium. Rename and hide.**

Rename Data to Drop to Exclude recent incomplete weeks; Local Seasonality to Country / seasonal pattern; Forecast Horizon to Weeks ahead; First/Last Reference Week to First/Last forecast date. Keep the country visible because a filename-derived choice or Paraguay fallback may be wrong. Keep detected Counts/Proportion visible and correctable, rather than trusting inference invisibly.

Move Horizon >= 0 into export settings with an explanation of which weeks it includes. Move Bags, Weight Exponent, Data Points per Knot, and other tuning controls under model-specific advanced settings. Copycat currently exposes eight controls, so this is not only an INFLAenza issue.

Results should prominently offer Forecast CSV and Forecast report. Move Parquet, per-model ZIP, raw quantile previews, and plot collections under More export options (`ui/tab_download.R`). Keep report languages. Combine Download into Results rather than maintaining a separate destination.

### 9. Make long runs and saved work easier to manage

**Priority: later, unless users regularly lose work. Effort: large. Improve execution and persistence.**

Retrospective has progress callbacks and a run-size summary, but fitting is invoked synchronously and there is no exposed cancellation action (`server/retrospective.R`, around line 1552). Previous-run loading asks users to extract a downloaded ZIP and choose a directory.

Keep the existing work estimate and blockers. Add background execution, stop-after-current-fit behavior, useful partial-result recovery, and targeted retries. These require execution changes; a cancel button alone will not solve synchronous blocking. Offer a single project archive that can be opened directly, preserving configuration and input provenance, with compatibility for current saved folders.

The repository already contains a desktop wrapper. Verify release readiness, then make the supported end-user launch path prominent in documentation; keep developer setup separate. Avoid making installation the first redesign project unless user feedback identifies it as the main blocker.

## Suggested delivery sequence

1. Fix configuration consistency and result freshness. Hide development models and advanced tuning; move templates beside upload and make primary actions easy to reach.
2. Connect weekly Data, Run, and Results/export. Simplify retrospective to one configuration per model and a compact comparison summary, with Research retaining the existing capabilities.
3. Add background jobs, direct project reopening, and optional heavy dependencies after the simple workflows are stable.

Validate with representative practitioners: ask them to produce a weekly forecast, change its date and rerun, download a report, and compare past performance. Record completion, misinterpretations, help requests, and stale-output mistakes. Use the current interface as the baseline. The priority order is a product/code review judgment, not a substitute for those observations or model benchmarking.
