nav_panel(
  title = "Test model performance", value = "compare",
  tags$p(class = "workflow-intro", "See how each model would have done on past weeks of your data, before relying on it for real-time forecasts. Set up the data and models and compare them, then review the results and export them."),
  uiOutput("comparison_freshness_ui"),
  navset_card_underline(id = "compare_nav",
nav_panel(
  title = "1. Data & setup", value = "setup",
  layout_columns(col_widths = c(4, 8),
    card(id = "comparison_setup",
      # The same sections, fields and help as Real-time forecast > 1. Data &
      # run (R/ui_helpers.R).
      setup_section(1, "Data"),
      setup_data_block("retrospective_file", "load_comparison_example", "retrospective_upload_status_ui",
        template_choices = c("One dataset" = "single",
                             "Several datasets in one file (with a retrospective_group column)" = "groups"),
        template_choice_id = "retrospective_template_choice", template_download_id = "download_retrospective_template",
        help = "compare_",
        extras = tagList(
          actionButton("use_forecast_data", "Use the real-time forecast's data and settings", class = "btn-outline-primary btn-sm mb-2"),
          tags$div(class = "saved-comparison-open",
            tags$label(class = "control-label d-block mb-0", "Open a saved comparison"),
            helpText("The .zip from Save comparison, or that zip unzipped into a folder."),
            fileInput("retrospective_archive", NULL, accept = ".zip", buttonLabel = "Choose .zip...",
                      placeholder = "No zip chosen"),
            # The browser's folder picker: every file in the folder is
            # uploaded, and www/comparison-folder.js sends their paths.
            htmltools::tagQuery(fileInput("retrospective_folder", NULL, multiple = TRUE, buttonLabel = "Choose folder...",
                                          placeholder = "No folder chosen"))$
              find("input")$filter(function(x, i) identical(x$attribs$type, "file"))$
              addAttrs(webkitdirectory = NA, directory = NA)$allTags()))),
      tags$hr(),
      setup_section(2, "Settings"),
      div(id = "retrospective_single_data_type_block", setup_data_type_field("retrospective_", "compare_")),
      div(id = "retrospective_single_seasonality_block", setup_country_field(epizone_choices, "retrospective_", "compare_")),
      uiOutput("retrospective_group_seasonality_ui"),
      selectInput("retrospective_start_week", "First forecast week", NULL),
      selectInput("retrospective_end_week", "Last forecast week", NULL),
      helpText("Each past forecast is made in its forecast week, as in Real-time forecast: it uses only data from before that week, and week 0 of the forecast is that week itself."),
      setup_weeks_ahead_field("retrospective_horizon", "compare_"),
      setup_data_to_drop_field("retrospective_", "compare_",
        note = helpText("Use the same setting as your weekly forecast so the comparison reflects the delay you work with in practice.")),
      tags$hr(),
      setup_section(3, "Models"),
      helpText("Tick the configurations to compare. Regular Baseline is always included as the reference, and a median combined forecast of one configuration of each model is built automatically, as in Real-time forecast (change it under 2. Results). After a comparison, ticking more configurations and comparing again fits only the new ones. These are the same configurations as Generate forecast: add variants here to test settings, then forecast with the best one."),
      uiOutput("compare_model_configs_ui"),
      setup_model_settings_files("_compare"),
      tags$hr(),
      setup_section(4, "Advanced settings"),
      setup_seasons_growth("retrospective_"),
      tags$details(tags$summary("INFLAenza spatial and seasonal files"),
        helpText("These files apply only to this comparison's dataset. Choose the matching settings in an INFLAenza configuration to use them."),
        fileInput("retrospective_neighbor_graph_file", "Neighbor graph", accept = ".csv"),
        uiOutput("retrospective_neighbor_graph_status_ui"),
        fileInput("retrospective_season_groups_file", "Seasonal groups", accept = ".csv"),
        uiOutput("retrospective_season_groups_status_ui")),
      tags$details(tags$summary("Comparison name"),
        textInput("retrospective_run_name", "Name (optional)", ""),
        helpText("Used for the saved comparison's file name. Leave blank to use the data file's name.")),
      uiOutput("comparison_safeguards_ui"),
      setup_run_area("retrospective_run_size_ui", "run_retrospective", "Compare models", "view_comparison_results",
                     uiOutput("retrospective_run_blockers_ui"), uiOutput("comparison_job_setup_ui"))
    ),
    tags$div(class = "data-tab-scroll-panel",
      uiOutput("comparison_data_empty_ui"),
      conditionalPanel("output.comparison_has_data",
        card(card_header("Target group"),
          layout_columns(col_widths = c(2, 8, 2),
            actionButton("previous_comparison_data_group", NULL, icon = icon("chevron-left"), width = "100%"),
            selectizeInput("comparison_data_group", NULL, choices = NULL, width = "100%"),
            actionButton("next_comparison_data_group", NULL, icon = icon("chevron-right"), width = "100%"))),
        card(card_header("Time series"),
          tags$p(class = "plot-helper-text", "The shaded weeks are the past forecast weeks that will be forecast and scored. Each forecast uses only the data from before its week."),
          plotOutput("comparison_time_series_plot", height = "380px")),
        uiOutput("comparison_training_series_ui"),
        card(card_header("Season comparison"),
          plotOutput("comparison_resp_season_plot", height = "380px")),
        card(card_header("Data preview"), DTOutput("comparison_data_preview", fill = FALSE))
      )
    )
  )
),
nav_panel(
  title = "2. Results", value = "results",
    div(id = "comparison_results",
      uiOutput("comparison_job_ui"),
      uiOutput("comparison_empty_ui"),
      conditionalPanel("output.comparison_has_results",
        div(class = "alert alert-info",
          strong("About this comparison. "),
          "This uses finalized uploaded data, not archived real-time snapshots. Scores describe this dataset; they do not guarantee future forecast performance."),
        uiOutput("retrospective_overall_pooled_card_ui"),
        card(card_header("Model performance"),
          uiOutput("retrospective_group_select_ui"),
          uiOutput("retrospective_plain_summary_ui"),
          uiOutput("comparison_notes_ui"),
          p("Relative WIS: lower is better; 1 equals the named baseline. Coverage describes how often observations fall inside forecast intervals. Compare the number of evaluated targets before interpreting a ranking."),
          uiOutput("retrospective_group_scoring_reference_note_ui"),
          checkboxInput("comparison_all_metrics", "Show all scoring metrics", FALSE),
          DTOutput("retrospective_score_overall_table", fill = FALSE),
          uiOutput("comparison_use_best_ui"),
          tags$details(tags$summary("Explore forecasts and score breakdowns"),
            tags$p(class = "plot-helper-text", "To save every plot in one file, use",
              actionLink("comparison_go_export_plots", "3. Export \u203a Download plots (.pdf)")),
            uiOutput("retrospective_plot_model_ui"),
            uiOutput("comparison_plot_group_ui"),
            uiOutput("retrospective_forecast_plot_message_ui"),
            plotOutput("retrospective_ensemble_forecast_plot", height = "auto"),
            navset_underline(
              nav_panel("Target groups", plotOutput("retrospective_score_target_group_plot", height = "auto")),
              nav_panel("Forecast weeks", plotOutput("retrospective_score_forecast_date_plot"))
            ))
        )
        ,
        # Same order and names as Real-time forecast's 2. Results.
        tags$details(tags$summary("Run summary and model status"), uiOutput("retrospective_run_summary_ui")),
        tags$details(tags$summary("Customize combined forecast"), uiOutput("retrospective_ensemble_controls_ui"))
      )
    )
),
nav_panel(
  title = "3. Export", value = "export",
  # Same layout as Real-time forecast's 3. Export.
  tags$p(class = "workflow-intro", "Save the comparison to open again later, and download the plots and the model settings used."),
  layout_columns(col_widths = c(6, 6),
    card(class = "app-card", card_header("Save this comparison"),
      tags$p("The saved comparison (.zip) holds everything needed to see these results again without rerunning the models:"),
      tags$ul(
        tags$li("the data the comparison used, and its settings (weeks ahead, country, data type, excluded weeks and seasons, growth limit);"),
        tags$li("the model configurations and which joined the combined forecast, plus the model settings file;"),
        tags$li("every past forecast, for every model and forecast week;"),
        tags$li("the scores: for each forecast, overall, by target group and by forecast week.")),
      tags$p("Open it later under 1. Data & setup to see the same summary, tables and plots, or to add model versions: only the new ones are fitted. The files inside are plain CSV, so they can also be read in R or Excel."),
      downloadButton("download_retrospective_zip", "Save comparison (.zip)", class = "btn-primary"),
      uiOutput("comparison_export_status_ui")),
    card(class = "app-card", card_header("Plots and settings"),
      tags$p("One PDF with every plot from 2. Results: accuracy by target group and by forecast week, then the past forecasts of the combined forecast and of each model, with up to 6 target groups on a page. With several datasets in one file, each dataset gets its own section."),
      downloadButton("download_comparison_plots_pdf", "Download plots (.pdf)", class = "btn-primary"),
      tags$hr(),
      tags$p("The settings of every model version in this comparison. Load it later with Load settings, on either page, to run the same versions again. To forecast with only the best version of each model, use Download best versions as settings under 2. Results."),
      downloadButton("download_comparison_model_settings", "Model settings used (.json)"))
  )
)
  )
)
