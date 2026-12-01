nav_panel(
  title = "2. Results", value = "results",
  uiOutput("forecast_result_summary_ui"),
  conditionalPanel("output.forecast_has_results",
    card(
      card_header("Forecast"),
      selectInput("forecast_result_model", "View forecast", choices = NULL),
      plotOutput("forecast_result_plot", height = "600px"),
      downloadButton("ensemble_plot_download", "Download this plot (.png)")
    ),
    uiOutput("forecast_warnings_ui"),
    tags$details(tags$summary("Model run details"), uiOutput("forecast_run_status_ui"))
  ),
tags$details(tags$summary("Customize combined forecast"),
      control_section(
        "Run Model",
        actionButton(
          "run_ensemble",
          "Update combined forecast"
        )
      ),
      control_section(
        "Ensemble Method",
        radioButtons(
          "ensemble_method",
          "How should member forecasts be combined?",
          choices = c(
            "Median (robust, recommended)" = "median",
            "Average"                      = "mean",
            "Blend distributions (wider ranges)" = "linear_pool"
          ),
          selected = "median"
        ),
        helpText(
          "Median and Average combine the models' forecasts point by point; Median is ",
          "least affected by one unusual model. Blend distributions mixes the models' ",
          "full forecast ranges, which usually gives wider ranges when models disagree."
        )
      ),
      control_section(
        "Ensemble Members",
        selectizeInput(
          "ensemble_models",
          "Select at least two models to include in the ensemble:",
          width = "100%",
          multiple = TRUE,
          choices = NULL,
          options = list(
            placeholder = "Run at least two models to populate this input",
            plugins = list("remove_button")
          )
        )
      ),
      control_section(
        "Outside Model Upload",
        helpText(
          "Add a forecast from an external model to the ensemble. Download the template below, fill in the 'value' and 'model' columns, then upload it."
        ),
        uiOutput("outside_model_template_ui"),
        fileInput(
          "outside_model_file",
          label = NULL,
          buttonLabel = "Browse...",
          placeholder = "Upload outside model (.csv)",
          accept = ".csv",
          width = "100%"
        ),
        uiOutput("outside_model_validation_ui"),
        uiOutput("outside_models_loaded_ui")
      )
    )
)
