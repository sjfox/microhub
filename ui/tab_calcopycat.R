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
      control_section(
        "Model Settings",
        numericInput(
          "recent_weeks_touse_cal",
          label = tagList(
            "Weeks of recent trend to match",
            modal_info_link("modal_recent_weeks")
          ),
          value = 12,
          min = 3,
          max = 50
        ),
        numericInput(
          "resp_week_range_cal",
          label = tagList(
            "Respiratory Week Range",
            modal_info_link("modal_calcopycat_week_range")
          ),
          value = 2,
          min = 0,
          max = 10
        ),
        checkboxInput(
          "calcopycat_level_matching",
          "Also match on how large the season is so far",
          value = FALSE
        ),
        helpText("Prefers past seasons at a similar level, not just a similar trend. Helped influenza in the lab's US backtests; test it under Compare past performance before relying on it."),
        radioButtons(
          "calcopycat_share_groups",
          label = tagList(
            "Group Trajectories",
            modal_info_link("modal_calcopycat_share_groups")
          ),
          choices = c(
            "Shared (all groups)"    = "shared",
            "Individual (per group)" = "individual"
          ),
          selected = "shared"
        )
      )
    ),
    plot_output = plotOutput("calcopycat_plots", height = "600px"),
    download_button = downloadButton(
      "calcopycat_plot_download",
      "Download Copycat Plot (.png)"
    )
  )
)
