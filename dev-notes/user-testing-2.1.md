# User testing before the 2.1 release

Restart the app first so you are testing the current code.

## Weekly forecast
1. Click **Try example data**. The blurb should say Zone B (September–May) and the best guess should say "exclude 0 weeks".
2. Click **Generate forecast** (about 30 s). The banner should list INFLAenza, Copycat, flexGBQR and STArima.
3. Change **Weeks ahead** to 3. The yellow "out of date" banner should appear and the old green status should clear. Generate again.
4. Open the info icons beside Forecast date, Exclude recent incomplete weeks and Weeks ahead. Check that they read plainly.

## Your own data
5. Upload a real file from a different country (e.g. Paraguay, Australia) and check the zone and season months it picks.
6. Upload a deliberately bad file (delete two weeks, blank a few values). Note how many rounds of fixing it takes, since only the first problem is reported.
7. Set **Exclude recent incomplete weeks** to 1. The line under Forecast date should show that week as excluded, and the plot key should add "Dropped from fit".

## Model configurations
8. On Generate forecast's model list, click the copy icon on STArima, set K to 5 and tick both. Generate. Both should run, labelled "STArima (K: 5)". Then choose them under **Customize combined forecast**.
9. Open **Save, load or reset model settings**. Save to a file, reset, load the file, and check the list comes back.
9b. On Compare past performance, open **Load or save model settings** under "3. Compare models" and load the file from step 9 with **Add to my list**. Only versions not already in the list should be added, a message should name the ones skipped, and every version in the file should be ticked for Compare. Load it again with **Replace** and check the list matches the file.
10. Research › INFLAenza: upload a neighbour graph (template in `data/`) and click the "use this graph" button. INFLAenza should stay ticked on the Forecast page.

## Export
11. Download the report in English, Spanish and Portuguese. Check that the intro text fits and the tables match the plot.
12. Download the forecast data as a single CSV, as one file per model, and as hub files. Hub files come pre-filled with team "MicroHub" and target "wk inc": check the file names and the `location` column with those, then try a team name with spaces or punctuation and check how it is cleaned up in the file names.
13. Download plots (.pdf): there should be one page per model.

## Compare past performance
14. Click **Use forecast dataset**, pick about 8 forecast weeks, click **Compare models**. Try **Stop after current fit** once, then run it again to the end.
15. Read the "In short" summary and the table. Coverage should show as 90.0%-style values. Open **Explore forecasts and score breakdowns**.
16. Under "Best version of each model you tested", click **Use these versions in my weekly forecast**, then go back to the Forecast page and check the ticked list changed (only the best STArima version should stay ticked). The button only appears when a model was compared in two or more versions, so it relies on the STArima (K: 5) copy from step 8.
17. Click **Save comparison (.zip)**. Reopen it under **Use another dataset or open saved results**, then extend it by adding one model variant. Only the new variant should run.
18. Open a comparison saved by 2.1, if you have one, and check the model names look short.

## Builds (never tested)
19. Docker: run `docker compose up --build`, then repeat steps 1–2 and 14. FourCAT should also be addable here.
20. Mac and Windows desktop apps: on GitHub, go to Actions › Build Mac and Windows Desktop Apps › Run workflow, with "publish" left off. Download the run artifacts and repeat steps 1–2 and 14. On the Mac, saved comparisons should land in `~/Library/Application Support/org.R-project.R/R/MicroHub`.

## Things to note as you go (open decisions)
- Do you miss a numbers table on Results, rather than only in the PDF?
- Is the comparison's blank results panel while it runs confusing?
- Do any INFLAenza "did not converge" errors show up on your own data?
- Should this release be called 2.1.0 or 2.2.0?
