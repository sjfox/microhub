# Plan: two parallel workflows (Real-time forecast and Compare past performance)

Status: implemented on `phase-2-shared-workflow` (Phase 1 on main, Phase 2 on the branch; December 2026).

## Goal

Treat **Real-time forecast** and **Compare past performance** as two parallel
workflows. Users usually compare past performance in one session and make
real-time forecasts in another, so neither page should depend on the other.
Both follow the same steps (set up and run, see results, export) and share
the model configuration list, plotting functions and help.

Decisions already made:
- Research becomes the fourth step of Real-time forecast: **4. Explore models**.
- Compare gets its own settings. **Use forecast dataset** stays as an optional
  one-time shortcut.
- Top navigation: **Real-time forecast**, **Compare past performance**, Help.
- Compare's Export step is the saved comparison (.zip). It already contains
  everything needed to redraw every plot and table without rerunning (see
  section 3).

## 1. Navigation and names

- Rename the **Forecast** tab to **Real-time forecast**. Its internal value
  stays `"forecast"`, so existing links, `nav_select()` calls and scrolling
  code keep working.
- Remove the **Research** tab from the top bar (moved; see section 4).
- Real-time forecast steps: 1. Data & run · 2. Results · 3. Export ·
  4. Explore models.
- Compare past performance steps: 1. Data & setup · 2. Results · 3. Export.
- Update every piece of text that names the old places: "Forecast > Data & run",
  "Research > INFLAenza", "Generate forecast" where it means the page, and the
  replace-settings pop-up. Files: `server/model_configs.R`, `server/init.R`,
  `server/model_runs.R`, `R/model_configs.R`, `R/inla.R`, `ui/tab_home.R`,
  `www/content/*.md`, `README.md`, `NEWS.md`.

## 2. Compare past performance: three steps

`ui/tab_retrospective.R` is rebuilt as a `navset_card_underline(id = "compare_nav")`
with three panels, matching the Real-time forecast layout.

### 1. Data & setup
Left column (settings, in the order you use them):
1. **Data**: upload weekly data, **Use forecast dataset** (shortcut), or
   **Open saved comparison (.zip)**. Opening a saved comparison is shown
   openly instead of being hidden under "Use another dataset or open saved
   results", since it is how people return to earlier work.
2. **Evaluation period**: data type, country, first and last forecast week,
   weeks ahead, exclude recent incomplete weeks (unchanged).
3. **Advanced settings** (new, Compare's own): seasons to leave out of
   training, and the cap on implausibly fast growth. See section 5.
4. **Models**: the shared configuration list, plus Load or save model settings.
5. **Compare models** button, run size, stop button and progress.

Right column (new): **what data you are comparing on**.
- The same plots as Data & run, drawn from Compare's own dataset:
  **Uploaded time series** and **Respiratory season comparison**, with a
  target-group picker (previous and next buttons like Data & run).
- The time-series plot shades the **evaluation period** (first to last
  forecast week) and marks the weeks excluded as incomplete, so it is clear
  which weeks get forecast and scored.
- **Training series after leaving out seasons** when seasons are left out,
  as on Data & run.
- **Data preview** table.

Code: the existing `plot_uploaded_time_series()` and
`plot_uploaded_resp_season_series()` (`R/plot.R`) are reused with new output
ids. The time-series plot gets an optional `evaluation_window` argument for the
shading. The Data & run page is unchanged unless that argument is given. The
season-join warning and training-series plot are moved into helpers so both
pages call the same code.

### 2. Results
- The current results panel (In short summary, Model performance table, best
  versions, Explore forecasts and score breakdowns) moves here unchanged.
- While a comparison runs, this tab shows the progress, which answers the open
  question about the blank results panel. When it finishes, the app switches
  to this tab instead of scrolling. If you are on another page, a notice says
  where the results are, as now.
- An empty state ("Your comparison will appear here; start with Data & setup")
  matches the Real-time forecast Results tab.

### 3. Export
- **Save comparison (.zip)** moves here with a plain description of what is
  inside and what it is for (section 3).
- The two score-plot downloads stay beside their plots in Results and are
  also listed here.

## 3. What the saved comparison contains (no change to the format)

The zip already holds everything needed to redraw every plot and table:
- the data the comparison used (`retrospective_source_data.csv`) and its
  settings (weeks ahead, country/zone, data type, excluded seasons, growth
  cap, recent weeks excluded, app version);
- the model configurations and combined-forecast members;
- every past forecast, per model and forecast week (the raw forecast files);
- the scores: per forecast, overall, by target group and by forecast week;
- which fits succeeded or failed, and any neighbour-graph or seasonal-group files.

Opening it reads these files back. It does not rerun the models, and it shows
the same summary, tables and plots. Extending it fits only new configurations.
The Export page will say this in a sentence or two. Opening will now also draw
the new data plots, since the source data are in the zip.

## 4. Research becomes "4. Explore models" under Real-time forecast

- Move the Research tab's contents into the Real-time forecast steps as the
  fourth panel: per-model pages (INFLAenza, Copycat, flexGBQR, STArima),
  Baselines, and Development (FourCAT). Methodology links, the INFLAenza
  neighbour-graph and seasonal-group uploads, and FourCAT stay where they are
  within it.
- New intro: "Try one model configuration at a time on your real-time data and
  see its forecast. Each forecast you run here is added to Results and Export."
  That has always been true, but the page never said so.
- Remove the separate Research freshness banner. The Real-time forecast page
  already shows one above its steps.
- Remove the duplicate **Reset all model settings to recommended** button.
  Data & run's **Save, load or reset model settings** already has it.
- Rename Compare's **Research options** checkbox to **Advanced options**, so it
  does not name a tab that no longer exists.
- Internal ids and the editor's `"research"` context stay as they are. This is
  a move of where things appear, not a rewrite.

## 5. Compare's own settings

- New Compare inputs: `retrospective_excluded_seasons` (choices filled in from
  Compare's dataset, like `excluded_seasons` on Data & run) and
  `retrospective_limit_growth` (on by default).
- `comparison_safeguards()` (`server/comparison_jobs.R`) reads these instead of
  the Real-time forecast's `excluded_seasons` and `limit_growth`.
- **Use forecast dataset** copies the data, country, data type, recent weeks
  excluded, seasons left out and growth cap once. Later changes on either page
  do not affect the other.
- Opening a saved comparison fills these inputs from its recorded settings.
- Compare remains a separate dataset (`retrospective$raw_data`), as it is now.
  Only the model configuration list stays shared between the pages, as
  intended.

## 6. Tests and documentation

- Tests: add tests for the evaluation-window shading, for Compare's own
  settings (changing the Real-time forecast settings must not change a
  comparison), and for **Use forecast dataset** copying the settings. Update
  `tests/workflow-smoke.R` and any test that names Research or the old labels.
- Check in the running app: both pages work from a fresh start without
  touching the other; opening a saved comparison draws the data plots and
  results; Explore models runs a model and its forecast shows in Results.
- Update `NEWS.md`, `README.md`, help pop-ups, `ui/tab_home.R` and the
  user-testing checklist (`dev-notes/user-testing-2.1.md`) for the new layout.

## Size and order

About 500–700 lines changed, mostly moving UI and rewording. Suggested order,
each step testable on its own:
1. Compare's own settings (section 5): a behaviour change, so it goes first and
   is tested on its own.
2. Compare's three steps and the data plots (section 2).
3. Research into Explore models, and the renames (sections 1 and 4).
4. Text, help, NEWS, README and checklist (section 6).

This is a large layout change just before 2.1. It affects the open question
of whether to call the release 2.1.0 or 2.2.0: a new layout points to 2.2.0,
or to releasing 2.1 first and doing this as 2.2.
