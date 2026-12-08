**Forecast date, forecast week and reference date.** The *forecast date* is the day you make the forecast (Real-time forecast › Data & run). The *forecast week* is the week containing it, named by the Saturday that ends it (the hub *reference date*); results and comparisons use it. Models use only data from before the forecast week. "Weeks ahead" counts from it: week 0 is the forecast week itself (often not yet reported), week 1 is next week, and so on. In Test model performance, each past forecast is made in its own forecast week in the same way.

**Most likely value and ranges.** Each forecast is a range, not a single number. The line is the most likely value. The dark band is where the true value should fall about half the time (50% range); the light band is where it should fall about 95 times in 100 (95% range).

**Ensemble (combined forecast).** A forecast built by combining several models. Combined forecasts are usually more reliable than any single model, because the models' different mistakes partly cancel out.

**Baseline.** A deliberately simple forecast, such as "the next weeks will look like this week". It is the yardstick other models must beat.

**WIS (weighted interval score).** A measure of forecast error that rewards being close to the truth *and* having a range that is neither too wide nor too narrow. Lower is better.

**Relative WIS.** A model's WIS divided by the baseline's WIS on the same forecasts. Below 1 means the model was more accurate than the baseline (0.8 = 20% better); above 1 means it was worse.

**Coverage.** How often the truth fell inside a range. A good 95% range contains the truth about 95% of the time. Much lower means the model is overconfident; close to 100% with very wide ranges means it is too cautious.

**Incomplete weeks.** The most recent weeks of surveillance data are often still being reported and look artificially low. "Exclude recent incomplete weeks" leaves them out so they don't pull the forecast down.
