nav_panel(
  title = "1. Data & run", value = "setup",
  layout_columns(
    col_widths = c(4, 8),
    card(
      # The same sections, fields and help as Test model performance >
      # 1. Data & setup (R/ui_helpers.R).
      setup_section(1, "Data"),
      setup_data_block("dataframe", "load_example_data", "active_dataset_ui",
        template_choices = c("Without population" = "microhub-template.csv",
                             "With population" = "microhub-template-population.csv",
                             "Several datasets in one file (with a dataset column)" = "microhub-template-datasets.csv"),
        template_choice_id = "template_choice", template_download_id = "download_template"),
      tags$hr(),
      setup_section(2, "Settings"),
      div(id = "single_settings_block",
        setup_data_type_field(),
        setup_country_field(epizone_choices)),
      uiOutput("dataset_settings_ui"),
      dateInput("forecast_date", tagList("Forecast date", modal_info_link("modal_forecast_date")), value = Sys.Date()),
      uiOutput("forecast_weeks_ui"),
      setup_weeks_ahead_field("forecast_horizon"),
      setup_data_to_drop_field(note = uiOutput("incomplete_week_hint_ui")),
      tags$hr(),
      setup_section(3, "Models"),
      helpText("Tick the configurations to forecast with. A median combined forecast of one configuration of each model is built automatically when at least two succeed (change it under 2. Results). These are the same configurations as Test model performance: use the pencil to change settings, or the copy button to add a variant."),
      uiOutput("forecast_model_configs_ui"),
      setup_model_settings_files(),
      tags$hr(),
      setup_section(4, "Advanced settings"),
      setup_seasons_growth(),
      tags$details(tags$summary("Forecast output"),
        selectInput("forecast_output", "Weeks to include", choices = c("All" = "all", "Forecast week and later" = "horizon_gte_0"),
                    selected = "all")),
      setup_run_area("forecast_setup_summary_ui", "run_all_default_models", "Generate forecast", "view_forecast_results",
                     uiOutput("run_all_status_ui"))
    ), # end card
    tags$div(
      class = "data-tab-scroll-panel",
      data_dataset_picker_ui("data_dataset"),
      data_group_picker_ui("data_target_group_select"),
      card(
        card_header("Time series"),
        plotOutput("uploaded_time_series_plot", height = "380px")
      ),
      uiOutput("training_series_ui"),
      card(
        card_header("Season comparison"),
        plotOutput("uploaded_resp_season_plot", height = "380px")
      ),
      card(
        card_header("Data preview"),
        DTOutput("data_preview", fill = FALSE)
      )
    )
  ) # end layout_columns
) # end nav_panel Data
