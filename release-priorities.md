# MicroHub release priorities

Updated 11 November 2026, after the P0, Tier 1 and Tier 2 work on branch `inflaenza-rsv-testing` (uncommitted).
Test status: `Rscript run_tests.R` gives 1,085 expectations, 0 failed. `tests/workflow-smoke.R` passes. An end-to-end run of all standard models on the example data completes in about 14 seconds with flexGBQR set to Quick.

## Done in this round

**Release blockers (P0)**
- Docker, macOS and Windows builds install every package the app loads, and their startup checks now load them all.
- The Windows background-comparison process check no longer kills the worker.
- Plots go to a temporary folder for each session. Saved comparisons go to a per-user folder when the app runs from a `.app` bundle or a read-only folder (`MICROHUB_DATA_DIR` overrides this).
- The Results plot download works and saves the model on screen.
- `run_tests.R` runs the whole suite.

**Tier 1**
- Proportion data mislabelled as Counts is rejected with a plain explanation. Switching the type re-checks the data, which already happened for Counts → Proportion.
- Weeks ahead must be a whole number from 1 to 6, on both Forecast and Compare.
- The progress bar names each model as it runs ("model 3 of 8").
- A step stopped by a missing input says so instead of failing with a blank message.
- Ensemble rebuild failures show a message.
- INFLAenza results are reproducible: seeded sampling ported from foxforecastingops, and the caller's random state is restored. If a censored Beta fit fails, it falls back to clamping. The censored fit itself works on this Mac with 5 groups, about 230 weeks and 10% zeros.
- Help text no longer sends users to the Data tab for INFLAenza uploads.

**Tier 2**
- **Copycat is now the former CalCopycat.** It uses calendar-accurate anchors, skips candidate periods with missing weeks, has optional matching on season size, and is reproducible. The old spline Copycat moved to Development as "Spline Copycat (legacy)".
  - Example data, 20 dates, horizons 1–4: Copycat had mean WIS 30.1 with 95% coverage of 0.93; Spline Copycat had 32.0 with 0.52.
  - On these data the foxforecastingops defaults (4-week window, level matching) were slightly worse (31.1), so the app keeps a 12-week window with level matching off.
- **flexGBQR** replaces newGBQR and parGBQR. Its fitting speed is Quick (formerly parGBQR, about 6× faster, now the default) or Thorough (formerly newGBQR).
  - Seasons now follow the country's epidemic zone instead of the calendar year, and training uses in-season weeks only.
  - Mean WIS relative to the old newGBQR, across Paraguay, KDCA and 5 US states: Thorough 0.98–1.02, Quick 0.95–1.00.
  - Saved comparisons containing parGBQR still open.
  - Fixed a crash when only one training season is present.
- **"Limit implausibly fast growth"** is on by default. It caps non-baseline forecasts at the 99th percentile of the user's own k-week rises, in both the weekly forecast and comparisons. Baselines are untouched.
- **"Things to check"** on Results is a plain-language list. It flags stale data, very wide upper ranges, values far above the record, and models that disagree more than 2×. Nothing is dropped automatically.
- **"Use data starting from"** under Forecast → Advanced settings, with a one-click "ignore data before 2022" option for the pandemic years.

## Remaining priorities

### A. Before release
1. **Run the real builds.** The package-list fixes have only been checked by reading the build scripts. Build the Docker image and the macOS and Windows desktop apps, open each, and run Generate forecast and a short comparison.
   - On macOS, confirm comparisons save to `~/Library/Application Support/org.R-project.R/R/MicroHub` and the bundle stays unmodified.
   - On Windows, confirm a comparison runs to completion.
2. **Apply "Use data starting from" to Compare past performance.** It currently affects only the weekly forecast, so users can't test whether dropping early years helps. The RSV evidence for it is strong: 0.71 relative WIS for INFLAenza.
3. **Record the safeguard settings in saved comparisons.** Saved comparisons don't record whether the growth cap was on, so reopened results can't show it.
4. **Commit in reviewable pieces:** packaging, Tier 1, Copycat, flexGBQR, safeguards.

### B. Shortly after release (evidence and model quality)
5. **Re-test Copycat defaults on more data.** The choice of window length and level matching rests on one small dataset (Paraguay, 2.7 years). Run comparisons on KDCA and the US exercise data with 4 vs 12 weeks and level matching on vs off.
6. **Check flexGBQR's season windows by zone.** Zones D and E share one season start, and no zone is treated as tropical. Check a few D/E and tropical countries, and add a "no season filter" rule for tropical zones if needed.
7. **Show live per-model status during a run.** The progress bar is live, but the status list only fills in at the end because the run is synchronous. Fixing this means running the weekly forecast in the background (see item 16).
8. **Retire the duplicate helper file.** `R/GBQR_main_fxns.R` still defines `default_gbqr_week_windows()` and `default_gbqr_peak_week()`. It isn't loaded, but remove it to avoid confusion.

### C. Usability
9. **Merge Export into Results.** Show why the report button is disabled when there's no ensemble.
10. **INFLAenza wording:**
    - Rename "Default/Smaller/Tiny" to "How quickly trends can change: Flexible / Moderate / Steady".
    - Cut Group structure to 3 plain options.
11. **Ensemble wording:**
    - Fix the help text that calls a linear pool "often more principled".
    - Relabel the methods: "Median (robust, recommended)", "Average", "Blend distributions (wider intervals)".
12. **Plain names:** rename "Opt Baseline" and explain Relative WIS where it's shown.
13. **Shrink what ships.**
    - Builds copy all of `data/` (158 MB of unused rt-data, rt-forecasts, KDCA and sirsea2 files) plus 3 × 48 MB FourCAT checkpoints.
    - Add `old INLA/`, `Claude outputs/`, `src-tauri/` and `desktop-ui/` to `.dockerignore`.
    - Remove the committed `sirsea2.exe` files.

### D. Later
14. **Season peak size and peak week forecasts** from Copycat trajectories (foxforecastingops `flu/models/copycat/R/pipeline.R`).
15. **Model features:**
    - flexGBQR: season-to-date and holiday features, plus a regular weekly grid so lags handle gaps.
    - INFLAenza: a holiday term and a cap at 1.5× the observed maximum.
16. **Hosted mode:**
    - Run the weekly forecast in a background process (this also enables live status).
    - Hide the folder picker.
    - Clean up old saved runs.
17. **Strict hub-format export:** `location`/`target` columns, and leave out negative horizons by default.
18. **Dead code:**
    - Server outputs with no UI (`retrospective_status_table` and similar).
    - Select-all handlers for removed buttons.
    - `R/old/` and the unused `wrangle_inla_*` functions.
19. **FourCAT proportion support**, or make it an optional install.
