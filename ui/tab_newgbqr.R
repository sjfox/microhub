nav_panel(
  title = "flexGBQR",
  model_tab_shell(
    summary_text = ui_summary("newgbqr"),
    methodology_link_id = "modal_newgbqr_methodology",
    controls = explore_variant_controls("newgbqr", "flexGBQR"),
    plot_output = explore_plot_output("newgbqr"),
    plot_help = EXPLORE_PLOT_HELP,
    download_button = downloadButton(
      "newgbqr_plot_download",
      "Download flexGBQR Plot (.png)"
    )
  )
) # end nav_panel flexGBQR
