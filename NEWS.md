# MicroHub 2.1.0

## Workflow
- **Two parallel workflows.** **Test model performance** (formerly Compare past performance) and **Real-time forecast** (formerly Forecast) each have their own data and settings and the same steps: set up and run, results, export. They share the list of model configurations.
- **Test model performance** now has three steps. **1. Data & setup** shows the data being compared, with the same plots as Data & run and the past forecast weeks shaded. **2. Results** shows progress while a comparison runs and opens when it finishes. **3. Export** explains what the saved comparison holds.
- Test model performance has its own **seasons to leave out of training** and **growth limit** (previously taken from the Forecast page). **Use the real-time forecast's data and settings** copies the data and these settings once, and opening a saved comparison restores its own.
- **Try example data** on Test model performance loads finalized weekly influenza hospital admissions for the same five US states as the forecast example, February 2022 to July 2026, with the forecast weeks set to the 2025–26 season from November to the end of March.
- The Research tab is now **Real-time forecast › 4. Explore models**, which says that forecasts run there are added to Results and Export. The comparison page's "Research options" switch is gone: its features are always available where they belong. Older extracted folders open from Data & setup, the grouped template is a template choice, INFLAenza files and the comparison name are under Advanced settings, experimental models are in the model list (marked experimental), the reference and combined forecast can be changed under Results, and comparing again after adding configurations always fits only the new ones (the combined forecast is rebuilt to include them).
- One **Generate forecast** button runs the standard models and builds a median ensemble; results show who was included.
- Results go out of date when settings change, with a banner, so forecasts made with different settings are never mixed.
- **Test model performance** runs in the background with progress and a stop button, can be saved and reopened, and now has **Exclude recent incomplete weeks** to mimic reporting delays.
- New **Forecast hub submission files** export (one hubverse CSV per model).
- Season-aware training: leave whole seasons (e.g. 2020–21) out of training. Optional cap on implausibly fast growth (on by default).
- Plots carry a plain-language key; the app version is shown in the navigation bar and PDF report.
- **Test model performance** opens with a short plain-language summary (how the combined forecast compared with the baseline, the best single model, and whether its ranges were well calibrated). Models run with default settings are shown by name alone; the table shows coverage as a percentage with its target, and the target-group heatmap no longer cuts off its title or overlaps labels.
- Download and other secondary buttons no longer look disabled. The seasonal zone is described by when its season usually runs (e.g. "Southern winter season, usually May–November"), and the Opt Baseline is now called the Optimal Baseline.
- Help for Data type, Exclude recent incomplete weeks and Weeks ahead rewritten in plain language.
- Once data are loaded, the Data tab gives a **best guess of how many recent weeks to exclude** as incomplete (0 to 4). It compares the latest weeks with what the 4 weeks before them suggest, and looks for the shape late reporting leaves: each week further below than the one before. Guidance only; the setting is not changed.
- Data problems are flagged before a forecast is run, not after: the line under the forecast date warns when the latest data are 2 or more weeks old, and the training-series plot warns about large jumps where seasons were left out.
- **Test model performance** uses the forecast's "Exclude recent incomplete weeks" setting when it reuses the forecast dataset, and never scores against, or forecasts from, the weeks it excludes.
- New example data, from workshop Exercise 1: weekly influenza hospital admissions for five US states (Delaware, Florida, Georgia, Maryland, North Carolina), September 2023 to January 2026, with the forecast date set to 7 January 2026. The app explains the example and sets the country to the United States (Zone B, season usually September–May).
- **Generate forecast** and **View results** now sit below the settings, in a narrower settings column. Export options are always shown, with **Download plots (.pdf)** next to the forecast data download.
- The forecast report is much shorter: a header with the forecast date, latest data and models combined, then for each target group the forecast plot and a table of the most likely values with 50% and 95% ranges (previously 90%). It no longer assumes the data are SARI.

- **Many target groups.** Forecast plots on 2. Results (both workflows) show one target group at a time, with previous and next buttons, and an **All groups** view when there are 6 or fewer. Plot PDFs put at most 6 target groups on a page, and the accuracy-by-target-group heatmap turns sideways and grows taller beyond 8 groups.
- **Test model performance › 3. Export** has one **Download plots (.pdf)** with every Results plot (accuracy by target group and by forecast week, then the past forecasts of the combined forecast and of each model), replacing the separate Download plot buttons. The tables under the score plots are gone (the numbers are in the saved comparison's CSV files), and the score table no longer runs over the text below it when all metrics are shown.
- **Model settings files with results.** A saved comparison now includes `microhub-model-settings.json`, and Real-time forecast › 3. Export has **Model settings used (.json)**: the settings of every version behind the current forecasts. Either file opens with **Load settings**.
- **Shared model configurations.** One list of models and their settings is used by **Generate forecast**, **Test model performance** and **Explore models** (previously the forecast used the Research settings while the standard comparison always used defaults). Each configuration has a Forecast tick and a Compare tick, can be edited in place, and any model can have several configurations ("STArima (K: 5)") that run side by side and join the combined forecast. **Test several values** adds one configuration per combination of chosen values. Settings can be saved to a file, loaded and reset. A settings file can also be loaded on **Test model performance**, where its configurations are ticked for Compare, and either page can add a loaded file to the current list instead of replacing it.
- Comparison results offer **Use these versions in my weekly forecast** (the best of each compared model), and note when two configurations of a model produced identical forecasts. Opening a saved comparison adds its configurations to the list, and extending one fits only new configurations. Comparisons saved by earlier versions open with today's short names (e.g. "flexGBQR (Bags: 10 · Rounds: 20)" instead of every setting spelled out).
- flexGBQR's boosting rounds and leaves per tree, previously comparison-only, can now be used in forecasts too.
- The combined forecast includes one configuration of each model by default (the first in the list); choose other members under **Customize combined forecast**. If only variants of one model were run, all of them are combined. FourCAT can be added to Generate forecast but is not a default member. INFLAenza's spatial structure (neighbor graph) is offered only on Real-time forecast › Explore models › INFLAenza.
- Clearer terms: past forecasts in a comparison are listed by **forecast week** (the week a forecast is made in, as in Real-time forecast) rather than "forecast date", and the ensemble is called the **combined forecast** throughout, shown as "Combined forecast (Ensemble)" where its stored name appears. When a comparison finishes, 2. Results opens (or a message says where the results are if you are elsewhere).
- When the comparison reuses the forecast dataset, it now follows the country and data type the upload or example data set (previously it could keep the previous country, for example Paraguay for the US example).

## Models
- **Copycat** is now the former CalCopycat (calendar-accurate analogue matching, reproducible). The original spline-based Copycat has been removed (its ranges were far too narrow in validation).
- **flexGBQR** replaces newGBQR and parGBQR (Quick and Thorough fitting speeds).
- New **STArima** model: ARIMA with a smooth Fourier seasonal curve on a Box-Cox scale, with bootstrapped simulation. The **Fourier terms (K)** setting (default 3) can also be chosen for each group automatically. In validation it was more accurate and better calibrated than the STL-based version first developed, which carried last year's season timing into this year's forecasts.
- INFLAenza: seeded sampling, neighbor-graph and season-group options, Beta likelihood for proportions.
- Seasonal Baseline: optional **Follow the current level** setting moves the typical-year curve to match the last 3 weeks, and **Recalibrate uncertainty** sizes its ranges by horizon from past changes (both off by default). Groups that cannot be fit are skipped instead of stopping the model.

## Bug fixes
- FourCAT forecasts were labelled one week late and ignored the newest week of data.
- **Test model performance** labelled every model's forecasts one week late, and skipped the last week ahead, whenever recent weeks were excluded as incomplete.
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
