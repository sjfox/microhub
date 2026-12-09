nav_panel(
  title = "Copycat",
  model_tab_shell(
    summary_text = ui_summary("calcopycat"),
    methodology_link_id = "modal_calcopycat_methodology",
    controls = explore_variant_controls("calcopycat", "Copycat"),
    plot_output = explore_plot_output("calcopycat"),
    plot_help = EXPLORE_PLOT_HELP,
    download_button = downloadButton(
      "calcopycat_plot_download",
      "Download Copycat Plot (.png)"
    )
  )
)
