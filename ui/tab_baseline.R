nav_panel(
  title = "Baselines",
  navset_card_underline(
    nav_panel(
      "Regular Baseline",
      model_tab_shell(
        summary_text = ui_summary("baseline-regular"),
        methodology_link_id = "modal_baseline_regular_methodology",
        controls = explore_variant_controls("baseline_regular", "Regular Baseline"),
        plot_output = explore_plot_output("baseline_regular"),
        plot_help = EXPLORE_PLOT_HELP,
        download_button = downloadButton(
          "baseline_regular_plot_download",
          "Download Regular Baseline Plot (.png)"
        )
      )
    ), # end nav_panel Regular Baseline
    nav_panel(
      "Seasonal Baseline",
      model_tab_shell(
        summary_text = ui_summary("baseline-seasonal"),
        methodology_link_id = "modal_baseline_seasonal_methodology",
        controls = explore_variant_controls("baseline_seasonal", "Seasonal Baseline"),
        plot_output = explore_plot_output("baseline_seasonal"),
        plot_help = EXPLORE_PLOT_HELP,
        download_button = downloadButton(
          "baseline_seasonal_plot_download",
          "Download Seasonal Baseline Plot (.png)"
        )
      )
    ), # end nav_panel Seasonal Baseline
    nav_panel(
      "Optimal Baseline",
      model_tab_shell(
        summary_text = ui_summary("baseline-opt"),
        methodology_link_id = "modal_baseline_opt_methodology",
        controls = explore_variant_controls("baseline_opt", "Optimal Baseline"),
        plot_output = explore_plot_output("baseline_opt"),
        plot_help = EXPLORE_PLOT_HELP,
        download_button = downloadButton(
          "baseline_opt_plot_download",
          "Download Optimal Baseline Plot (.png)"
        )
      )
    ) # end nav_panel Optimal Baseline
  ) # end navset_card_underline
) # end nav_panel Baseline
