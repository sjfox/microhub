# MicroHub 2.1.0

## Workflow
- One **Generate forecast** button runs the standard models and builds a median ensemble; results show who was included.
- Results go out of date when settings change, with a banner, so forecasts made with different settings are never mixed.
- **Compare past performance** runs in the background with progress and a stop button, can be saved and reopened, and now has **Exclude recent incomplete weeks** to mimic reporting delays.
- New **Forecast hub submission files** export (one hubverse CSV per model).
- Season-aware training: leave whole seasons (e.g. 2020–21) out of training. Optional cap on implausibly fast growth (on by default).
- Plots carry a plain-language key; the app version is shown in the navigation bar and PDF report.
- **Compare past performance** opens with a short plain-language summary (how the combined forecast compared with the baseline, the best single model, and whether its ranges were well calibrated). Models run with default settings are shown by name alone; the table shows coverage as a percentage with its target, and the target-group heatmap no longer cuts off its title or overlaps labels.
- Download and other secondary buttons no longer look disabled. The seasonal zone is described by when its season usually runs (e.g. "Southern winter season, usually May–November"), and the Opt Baseline is now called the Optimal Baseline.
- Help for Data type, Exclude recent incomplete weeks and Weeks ahead rewritten in plain language.
- A latest week that looks incomplete (less than half the three weeks before it) is flagged on the Data tab as soon as data load, with an **Exclude this week** button; the example data exclude their half-reported last week by default. Under the forecast date, the app says which week of data is used last and which weeks are forecast.
- Data problems are flagged before a forecast is run, not after: the line under the forecast date warns when the latest data are 2 or more weeks old, and the training-series plot warns about large jumps where seasons were left out.
- **Compare past performance** uses the forecast's "Exclude recent incomplete weeks" setting when it reuses the forecast dataset, and never scores against, or forecasts from, the weeks it excludes.
- New example data, from workshop Exercise 1: weekly influenza hospital admissions for five US states (Delaware, Florida, Georgia, Maryland, North Carolina), February 2022 to January 2026, with the forecast date set to 7 January 2026. The app explains the example and sets the country to the United States (Zone A).
- **Generate forecast** and **View results** now sit below the settings, in a narrower settings column. Export options are always shown, with **Download plots (.pdf)** next to the forecast data download.
- The forecast report is much shorter: a header with the forecast date, latest data and models combined, then for each target group the forecast plot and a table of the most likely values with 50% and 95% ranges (previously 90%). It no longer assumes the data are SARI.

## Models
- **Copycat** is now the former CalCopycat (calendar-accurate analogue matching, reproducible). The original spline-based Copycat has been removed (its ranges were far too narrow in validation).
- **flexGBQR** replaces newGBQR and parGBQR (Quick and Thorough fitting speeds).
- New **STArima** model: ARIMA with a smooth Fourier seasonal curve on a Box-Cox scale, with bootstrapped simulation. The **Fourier terms (K)** setting (default 3) can also be chosen for each group automatically. In validation it was more accurate and better calibrated than the STL-based version first developed, which carried last year's season timing into this year's forecasts.
- INFLAenza: seeded sampling, neighbor-graph and season-group options, Beta likelihood for proportions.
- Seasonal Baseline: optional **Follow the current level** setting moves the typical-year curve to match the last 3 weeks, and **Recalibrate uncertainty** sizes its ranges by horizon from past changes (both off by default). Groups that cannot be fit are skipped instead of stopping the model.

## Bug fixes
- FourCAT forecasts were labelled one week late and ignored the newest week of data.
- **Compare past performance** labelled every model's forecasts one week late, and skipped the last week ahead, whenever recent weeks were excluded as incomplete.
- INFLAenza's forecast-uncertainty setting had no effect (the prior was passed under a name INLA ignores).
- Seasonal Baseline forced the first and last week of the season to be equal (51-week cycle); it is now reproducible and explains when data are too short.
- Groups ending on different weeks received the wrong target dates.
- STArima failed with "object 'lambda' not found" when any week was missing.
- Dates written day-first (dd/mm/yyyy) are read correctly; outside-model uploads no longer break downloads.
- Zip downloads no longer need an external `zip` program (Windows).

## Release engineering
- Tests run on every pull request; the Docker image is only published from passing code.
- `validation/` suite scores all models on US (influenza, COVID-19, RSV; national, states, DC and Puerto Rico) and WHO data from 12 countries, through the standard retrospective pipeline.
- Version numbers are kept in sync from `R/version.R`.
