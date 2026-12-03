The **STArima** model is a regression with ARIMA errors. For each target group it describes the typical yearly shape with a smooth curve made of Fourier terms (pairs of sine and cosine waves with a 52-week period), and an automatically selected ARIMA model follows how this year departs from that shape, such as an early or large season.

The **Seasonal shape: Fourier terms (K)** setting controls how detailed the yearly curve can be:

- **K = 1** is a single smooth wave each year.
- **K = 3** (the default) allows a sharper peak or a season that rises and falls at different speeds.
- **Higher K** (up to 6) allows more detailed shapes, but can overfit when there are only a few seasons of data.
- **Choose for each group** fits K = 1 to 6 and keeps the one with the lowest AICc for each group. It takes about four times as long.

In validation on US and WHO data, trained from March 2022, K = 3 was slightly more accurate than choosing K for each group, and clearly more accurate than the STL-based seasonal model used before.

The model:

1. Applies a Box-Cox variance-stabilizing transformation, with the lambda chosen using a Guerrero-style seasonal stability criterion (kept between 0.25 and 1).
2. Fits `ARIMA(box_cox(value, lambda) ~ fourier(period = 52, K) + PDQ(0, 0, 0))`: the Fourier terms carry the seasonality, so no seasonal ARIMA terms are used.
3. Uses bootstrapped residual simulations to produce empirical quantiles, with forecasts floored at zero.

The seasonal model needs more than two years (105 weeks) of data. With less, STArima fits `ARIMA(box_cox(value, lambda))` with no seasonal terms. If a model cannot be fit for a group (for example a short or nearly all-zero series), STArima falls back to a plain ARIMA and then to a random walk.

When "Data Type" is set to Proportion (0-1), no Box-Cox transform is applied. Instead, the series is transformed with a logit before fitting, and the forecasts are inverse-logit transformed back to the proportion scale, which bounds them to (0, 1) rather than only flooring at zero.
