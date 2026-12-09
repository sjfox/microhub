nav_panel(
  title = "STArima",
  model_tab_shell(
    summary_text = ui_summary("starima"),
    methodology_link_id = "modal_starima_methodology",
    controls = explore_variant_controls("starima", "STArima"),
    plot_output = explore_plot_output("starima"),
    plot_help = EXPLORE_PLOT_HELP,
    download_button = downloadButton(
      "starima_plot_download",
      "Download STArima Plot (.png)"
    )
  )
)
