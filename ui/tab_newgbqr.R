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
      control_section(
        "Model Settings",
        radioButtons(
          "newgbqr_fit_method",
          label = "Fitting speed",
          choices = c(
            "Quick (recommended)" = "fast",
            "Thorough (one model per quantile, about 6 times slower)" = "full"
          ),
          selected = "fast"
        ),
        helpText("Quick fits one central model and builds the forecast range from its past errors. In backtests on three datasets it was as accurate as Thorough or better.")
      ),
      tags$details(
        tags$summary("Advanced model settings"),
        radioButtons(
          "newgbqr_model_type",
          label = tagList(
            "Learn from",
            modal_info_link("modal_newgbqr_model_type")
          ),
          choices = c(
            "All groups together (recommended)" = "global",
            "Each group separately" = "individual"
          ),
          selected = "global"
        ),
        numericInput(
          "newgbqr_num_bags",
          label = "Number of resampled model fits (bags)",
          value = 50,
          min = 10,
          max = 100,
          step = 1
        )
      )
    ),
    plot_output = plotOutput("newgbqr_plots", height = "600px"),
    download_button = downloadButton(
      "newgbqr_plot_download",
      "Download flexGBQR Plot (.png)"
    )
  )
) # end nav_panel flexGBQR
