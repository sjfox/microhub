nav_panel(
  title = "Baseline",
  navset_card_underline(
    nav_panel(
      "Regular Baseline",
      model_tab_shell(
        summary_text = ui_summary("baseline-regular"),
        methodology_link_id = "modal_baseline_regular_methodology",
        controls = control_section(
          "Run Model",
          actionButton(
            "run_baseline_regular",
            "Run Regular Baseline"
          )
        ),
        plot_output = plotOutput("baseline_regular_plots", height = "600px"),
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
        controls = tagList(
          control_section(
            "Run Model",
            actionButton(
              "run_baseline_seasonal",
              "Run Seasonal Baseline"
            )
          ),
          tags$details(
            tags$summary("Advanced Seasonal Baseline settings"),
            checkboxInput(
              "seasonal_follow_level",
              "Follow the current level",
              value = FALSE
            ),
            helpText(
              "Off (default): forecasts what a typical year looks like at this time of the season, ",
              "whatever the recent numbers are. On: keeps the seasonal shape but moves it up or down ",
              "to match the last 3 weeks of data. Turn it on if reporting has grown or shrunk a lot ",
              "compared with earlier years."
            ),
            conditionalPanel(
              "input.seasonal_follow_level",
              checkboxInput(
                "seasonal_recalibrate",
                "Recalibrate uncertainty",
                value = FALSE
              ),
              helpText(
                "Off (default): the range of possible values is as wide as the differences between ",
                "past years, at every week ahead. On: the range reflects how much the data have ",
                "drifted from the seasonal curve over the same number of weeks in the past, so it ",
                "is narrower and widens the further ahead you forecast."
              )
            )
          )
        ),
        plot_output = plotOutput("baseline_seasonal_plots", height = "600px"),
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
        controls = control_section(
          "Run Model",
          actionButton(
            "run_baseline_opt",
            "Run Optimal Baseline"
          )
        ),
        plot_output = plotOutput("baseline_opt_plots", height = "600px"),
        download_button = downloadButton(
          "baseline_opt_plot_download",
          "Download Optimal Baseline Plot (.png)"
        )
      )
    ) # end nav_panel Optimal Baseline
  ) # end navset_card_underline
) # end nav_panel Baseline
