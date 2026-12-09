nav_panel(
  title = "Copycat",
  model_tab_shell(
    summary_text = ui_summary("calcopycat"),
    methodology_link_id = "modal_calcopycat_methodology",
    controls = tagList(
      control_section(
        "Run Model",
        actionButton(
          "run_calcopycat",
          "Run Copycat"
        )
      ),
      control_section("Model Settings", uiOutput("research_config_ui_calcopycat"))
    ),
    plot_output = plotOutput("calcopycat_plots", height = "720px"),
    download_button = downloadButton(
      "calcopycat_plot_download",
      "Download Copycat Plot (.png)"
    )
  )
)
