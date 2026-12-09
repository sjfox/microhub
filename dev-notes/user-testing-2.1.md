# User testing before the 2.1 release

Restart the app first so you are testing the current code.

## Real-time forecast
1. Click **Try example data**. The blurb should say Zone B (September–May) and the best guess should say "exclude 0 weeks".
2. Click **Generate forecast** (about 30 s). The banner should list INFLAenza, Copycat, flexGBQR and STArima.
3. Change **Weeks ahead** to 3. The yellow "out of date" banner should appear and the old green status should clear. Generate again.
4. Open the info icons beside Forecast date, Exclude recent incomplete weeks and Weeks ahead. Check that they read plainly.

## Your own data
5. Upload a real file from a different country (e.g. Paraguay, Australia) and check the zone and season months it picks. If its dates are written like 04/10/2025, the note under the upload should say how they were read, with an example.
6. Upload a deliberately bad file (delete two weeks, blank a few values). Note how many rounds of fixing it takes, since only the first problem is reported.
7. Set **Exclude recent incomplete weeks** to 1. The line under Forecast date should show that week as excluded, and the plot should mark it as "Omitted" in the legend.

## Model configurations
8. On Generate forecast's model list, click the copy icon on STArima, set K to 5 and tick both. Generate. Both should run, labelled "STArima (K: 5)". Then choose them under **Customize combined forecast**.
9. Open **Save, load or reset model settings**. Save to a file, reset, load the file, and check the list comes back.
9b. On Test model performance › 1. Data & setup, open **Save, load or reset model settings** under "3. Models" and load the file from step 9 with **Add to my list**. Only versions not already in the list should be added, a message should name the ones skipped, and every version in the file should be ticked for Compare. Load it again with **Replace** and check the list matches the file.
10. Real-time forecast › 4. Explore models › INFLAenza: upload a neighbour graph (template in `data/`) and click the "use this graph" button. INFLAenza should stay ticked on Data & run.
10b. In Explore models › STArima, set K to 5 and select **Run STArima**. Its forecast should appear under **Forecast shown** and under 2. Results, the combined forecast should stay, and "STArima (K: 5)" should be in 3. Models, unticked. Type a variant name and run again: the name field should clear afterwards.
10c. Remove that variant in the Models list (trash icon). Only its forecast should go: the other results and the combined forecast stay, with no "out of date" banner. Rename a configuration that has a forecast: its forecast should keep showing under the new name.

## Export
11. The PDF report is no longer offered on 3. Export: check only **Download plots (.pdf)** and **Model settings used (.json)** are there under "Plots and settings".
12. Download the forecast data as a single CSV, as one file per model, and as hub files. Hub files come pre-filled with team "MicroHub" and target "wk inc": check the file names and the `location` column with those, then try a team name with spaces or punctuation and check how it is cleaned up in the file names.
13. Download plots (.pdf): there should be one page per model, with at most 6 target groups on a page. Also click **Model settings used (.json)**, then load that file with **Load settings** and check it brings back the versions behind the forecast.
13a. On 2. Results, the target-group picker should offer **All groups** (the five example states) and each state on its own; the arrows step through them. With your own file of more than 6 groups, there should be no All groups choice and the plot should stay readable.
13a2. On 3. Export, click **Save this week's forecast (.zip)**. The zip should hold the data file you uploaded, a forecasts CSV with every model and the combined forecast, the model settings (.json) and about-this-forecast.txt listing the forecast date, weeks ahead, excluded weeks, country and combined forecast members.

## Test model performance
13b. Restart the app and go straight to Test model performance. Click **Try example data**. The note should describe the five states, the country should be the United States, and the forecast weeks should run from 1 Nov 2025 to 28 Mar 2026 (shaded on the plot). Compare with the standard models and note how long it takes.
14. Without touching Real-time forecast, upload one of your own files under 1. Data & setup. The right-hand plots should show your data, and the shaded weeks should move as you change the first and last forecast week.
14b. Under **Advanced settings**, leave out a season. The training-series plot should appear, and Real-time forecast's own Advanced settings should be unchanged.
14c. Click **Use the real-time forecast's data and settings** after setting a season and the growth limit on Data & run. Both should be copied, and changing them afterwards on Data & run should not change Compare's.
14d. Pick about 8 forecast weeks and click **Compare models**. The page should switch to 2. Results and show progress. Try **Stop after current fit** once, then run it again to the end.
15. Read the "In short" summary and the table. The banner above should say the scores are a best case; with 8 forecast weeks the summary should warn that small differences are not reliable. The table should show 50% and 95% coverage as 90.0%-style values. Tick **Show all scoring metrics**: the table should grow and not run over the text below it. Open **Explore forecasts and score breakdowns**: pick a model and step through the target groups. There should be no download buttons or tables under the score plots.
16. Under "Best version of each model you tested", check the best STArima version is named (this relies on the STArima (K: 5) copy from step 8). Click **Use these versions in Real-time forecast** and confirm. In the Models list, the best STArima should be first among STArima's versions and the only one ticked for Generate forecast; **Go to Real-time forecast** should open Data & run. Generate the forecast: the combined forecast's members should include the best STArima. **Download best versions as settings (.json)** should still download the same versions.
17. Go to **3. Export** and read the description. Click **Download plots (.pdf)**: it should have the two score plots, then the combined forecast and each model with at most 6 target groups on a page. Click **Save comparison (.zip)** and check it holds `microhub-model-settings.json`; load that file with **Load settings** on either page. Change Compare's settings (country, forecast weeks, weeks ahead, Exclude recent incomplete weeks, Advanced settings, model ticks), then reopen the zip under 1. Data & setup. Results should open with the same tables and plots, every setting on 1. Data & setup should go back to how the comparison was run, and **Run summary and model status** should list them. Add one model variant and click Compare models again. Only the new variant should run, and it should join the combined forecast.
17b. Under 2. Results, open **Customize combined forecast** (below the plots, as on Real-time forecast), change the members and rebuild. Then check FourCAT appears in the model list with an "experimental" badge, and the INFLAenza files and comparison name are under 4. Advanced settings.
17c. Mirroring: put the two pages side by side. 1. Data & setup and 1. Data & run should have the same sections in the same order (Data, Settings, Models, Advanced settings, unnumbered) and the run button at the bottom. The Results pages should end with **Run summary and model status** and **Customize combined forecast**; the forecast plots should share colours (navy line, light-blue bands, black dots) and key. Each Export page should have two equal cards and a **Model settings used (.json)** button. Change a setting after a comparison: a banner should appear above the steps, as on Real-time forecast. With two STArima versions and flexGBQR ticked, the automatic combined forecast should hold one STArima and flexGBQR on both pages.
18. Unzip the comparison saved in step 17 and open the folder with **Choose folder** under 1. Data & setup (your browser may ask to confirm the upload). Results should match the zip. If you have a comparison saved by an earlier build, opening it should say it was saved by an older version.

## After the shared data code (branch phase-2-shared-workflow)
18b. On each page, upload a file with a missing column after loading good data. The problems should be listed and the good data should stay. Switch Data type to Proportion with count data: runs should be blocked with a message, and switching back should clear it.
18c. On each page, with results shown, upload another file. Both should ask "Replace current data?" in the same words. On Test model performance, an upload whose name has no country should show the country message.
18d. Open a saved comparison: no banner should appear. Change weeks ahead: "Settings changed" should appear; change it back: the banner should go.

## After the pre-release review (December 2026)
18e. Upload a file whose dataset names have accents, saved from Excel on Windows (CSV, not CSV UTF-8): it should load, with the names shown correctly.
18f. Upload a file with datasets Argentina and Brazil, then one with Brazil and Chile: Brazil should keep its country and Chile should get its own, not the previous file's.
18g. Upload a file with a value like "1,234": it should be refused, with a message about thousands separators.
18h. With forecasts shown, upload another file and confirm Replace, but use a bad file: the old data and forecasts should stay.
18i. On Test model performance, run a comparison with proportion data, then **Rebuild combined forecast**: its values should be proportions, not 0.
18j. Rename a configuration after a comparison and compare again: the run summary, the combined forecast's members and "Scored against" should use the new name.

## Builds (never tested)
19. Docker: run `docker compose up --build`, then repeat steps 1–2 and 14. FourCAT should also be addable here.
20. Mac and Windows desktop apps: on GitHub, go to Actions › Build Mac and Windows Desktop Apps › Run workflow, with "publish" left off. Download the run artifacts and repeat steps 1–2 and 14. On the Mac, saved comparisons should land in `~/Library/Application Support/org.R-project.R/R/MicroHub`.

## Things to note as you go (open decisions)
- Do you miss a numbers table on Results, rather than only in the PDF?
- Is it clear what you are comparing on 1. Data & setup, and does switching to 2. Results while it runs feel right?
- Do any INFLAenza "did not converge" errors show up on your own data?
- Decided: this release is 2.1.0.
