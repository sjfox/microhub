The **Seasonal Baseline** model uses a Generalized Additive Model (GAM) to capture and forecast seasonal trends in the target indicator. The GAM is trained on historical data using smooth splines over week-of-season. The fitted model extrapolates expected trajectories across forecast horizons, making it suitable for capturing seasonal dynamics and serving as a strong baseline for comparison with more complex models.

When "Data Type" is set to Proportion (0-1), the GAM is fit directly on the raw proportion using a Beta-distribution family (`mgcv::gam(family = betar())`) rather than transforming the value column first, so the model's variance naturally shrinks as the mean approaches 0 or 1.

By default the forecast is what a **typical year** looks like at this time of the season, regardless of the most recent weeks. That makes it a useful reference: it shows whether the current season is running above or below normal. Its range of possible values is the same at every horizon and reflects how much past years varied around the typical curve.

**Follow the current level** (under *Advanced Seasonal Baseline settings*, and as a setting in **Compare past performance**) keeps the seasonal shape but moves it up or down to match the last 3 weeks of data. Its range then reflects how much that gap between the data and the typical curve has changed over the same number of weeks in the past, so it widens with the horizon. Use it when reporting has grown or shrunk a lot compared with earlier years (for example, a change in how many sites report). It is not available for proportion data.

Use this when you expect strong and consistent seasonal patterns, such as in a well-characterized respiratory virus season.
