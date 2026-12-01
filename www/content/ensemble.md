The **Ensemble** model combines the selected set of models into one shared forecast. Three combination methods are available:

- **Median (robust, recommended)** — for each point of the forecast range (for example the most likely value, or the upper end of the 95% range), takes the middle value across the selected models. One unusual model has little effect. This is MicroHub's default and has performed well in forecasting hubs.
- **Average** — the same, but takes the average across models, so a single unusual model pulls the result more.
- **Blend distributions (wider ranges)** — mixes the models' full forecast ranges (a "linear pool"). When models disagree, the combined range becomes wider to cover all of them.

Use the Ensemble when you want a more stable result that is less sensitive to the quirks of any single model. Combination is powered by the [hubverse `hubEnsembles`](https://hubverse-org.github.io/hubEnsembles/) package.
