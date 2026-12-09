nav_panel(
  title = "flexGBQR",
  model_tab_shell(
    summary_text = ui_summary("newgbqr"),
    methodology_link_id = "modal_newgbqr_methodology",
    controls = tagList(
      control_section(
        "Run Model",
        actionButton(
          "run_newgbqr",
          "Run flexGBQR"
        )
      ),
      control_section("Model Settings", uiOutput("research_config_ui_newgbqr"))
    ),
    plot_output = plotOutput("newgbqr_plots", height = "720px"),
    download_button = downloadButton(
      "newgbqr_plot_download",
      "Download flexGBQR Plot (.png)"
    )
  )
) # end nav_panel flexGBQR
