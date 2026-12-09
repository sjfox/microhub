nav_panel(
  title = "Baselines",
  navset_card_underline(
    nav_panel("Regular Baseline",
      explore_model_page("baseline_regular", "Regular Baseline", "baseline-regular", "modal_baseline_regular_methodology")),
    nav_panel("Seasonal Baseline",
      explore_model_page("baseline_seasonal", "Seasonal Baseline", "baseline-seasonal", "modal_baseline_seasonal_methodology")),
    nav_panel("Optimal Baseline",
      explore_model_page("baseline_opt", "Optimal Baseline", "baseline-opt", "modal_baseline_opt_methodology"))
  )
)
