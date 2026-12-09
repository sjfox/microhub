**Forecast date, forecast week and reference date.** Each week is named by its last day (Saturday), like the epidemiological week. The *forecast date* is the day you make the forecast (Real-time forecast › Data & run). The *forecast week* is the week containing it, named by the Saturday that ends it (the hub *reference date*); results and comparisons use it. Models use only data from before the forecast week. "Weeks ahead" (the *horizon* in forecast networks) counts from it: week 0 is the forecast week itself (often not yet reported), week 1 is next week, and so on. In Test model performance, each past forecast is made in its own forecast week in the same way.

**Middle value and ranges.** Each forecast is a range, not a single number. The line is the middle value: the real value is equally likely to be above or below it. The dark band is where the true value should fall about half the time (50% range); the light band is where it should fall about 95 times in 100 (95% range).

**Ensemble (combined forecast).** A forecast built by combining several models. MicroHub uses the middle value of the models' forecasts. Combined forecasts are usually among the most accurate and rarely the worst, because the models' different mistakes partly cancel out, but check this in your own test.

**Baseline.** A deliberately simple forecast, such as "the next weeks will look like this week". It is the simple forecast other models must beat. Regular Baseline keeps the latest value as its middle; Seasonal Baseline follows the usual seasonal pattern and is harder to beat.

**WIS (weighted interval score).** A measure of forecast error that rewards being close to the truth *and* having a range that is neither too wide nor too narrow. Lower is better.

**Relative WIS.** A model's WIS divided by the baseline's WIS on the same forecasts. Below 1 means the model was more accurate than the baseline (0.8 = 20% smaller error); above 1 means it was worse.

**Coverage.** How often the truth fell inside a range. A good 50% range contains the truth about half the time, and a good 95% range about 95 times in 100. Much lower means the ranges are too narrow (overconfident); close to 100% with very wide ranges means they are too wide (too cautious). With only one season, these numbers are rough.

**Incomplete weeks.** The most recent weeks of surveillance data are often still being reported and look artificially low. "Exclude recent incomplete weeks" leaves them out so they don't pull the forecast down. A real fall looks the same, so check before excluding.
