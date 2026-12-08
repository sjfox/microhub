nav_panel(
  title = "1. Data & run", value = "setup",
  tags$p(class = "workflow-intro", "Upload weekly data, review the settings and models, then generate your forecast."),
  layout_columns(
    col_widths = c(4, 8),
    card(
      strong("Upload Data"),
      fileInput(
        "dataframe",
        "Choose CSV File",
        accept = c(
          "text/csv",
          "text/comma-separated-values,text/plain",
          ".csv"
        )
      ),
      tags$details(tags$summary("Need a template?"),
      tags$hr(),
      strong("Download Data Template"),
      helpText(HTML("Download the template and replace the example data with your target data.")),
      modal_info_link(
        "modal_template",
        label = " See instructions for using the data template.",
        icon = icon("circle-info"),
        style = "font-size: .875em;"
      ),
      radioButtons(
        "template_choice",
        label = NULL,
        choices = c(
          "Without population" = "microhub-template.csv",
          "With population"    = "microhub-template-population.csv"
        ),
        selected = "microhub-template.csv"
      ),
      downloadButton(
        "download_template",
        label = "Download Template (.csv)"
      )
      ),
      actionButton("load_example_data", "Try example data", class = "btn-outline-secondary btn-sm"),
      uiOutput("active_dataset_ui"),
      div(id = "error_message"),
      tags$hr(),
      strong("Settings for All Models"),
      radioButtons(
        "data_type",
        label = tagList(
          "Data Type",
          modal_info_link("modal_data_type")
        ),
        choices = c("Counts" = "count", "Proportion (0-1)" = "proportion"),
        selected = "count"
      ),
      dateInput(
        "forecast_date",
        label = tagList(
          "Forecast Date",
          modal_info_link("modal_forecast_date")
        ),
        value = Sys.Date()
      ),
      uiOutput("forecast_weeks_ui"),
      selectInput(
        "data_to_drop",
        label = tagList(
          "Exclude recent incomplete weeks",
          modal_info_link("modal_data_drop")
        ),
        choices = c("0 weeks",
                    "1 week" = "1 week",
                    "2 weeks" = "2 week",
                    "3 weeks" = "3 week",
                    "4 weeks" = "4 week"),
        selected = "0 weeks"
      ),
      uiOutput("incomplete_week_hint_ui"),
      # Country selector — drives the hidden seasonality radio below
      selectizeInput(
        inputId  = "country_select",
        label = tagList(
          "Country / seasonal pattern",
          modal_info_link("modal_seasonality")
        ),
        choices  = epizone_choices,
        selected = "Paraguay",
        width    = "100%",
        options  = list(
          placeholder = "Type to search countries\u2026",
          maxOptions  = length(epizone_choices)
        )
      ),
      # Zone badge — updates reactively when country changes
      uiOutput("zone_badge_ui"),
      # Hidden radio — still read by all models as input$seasonality
      shinyjs::hidden(
        radioButtons(
          inputId  = "seasonality",
          label    = NULL,
          choices  = list("A" = "A", "B" = "B", "C" = "C", "D" = "D", "E" = "E"),
          selected = "E"   # Paraguay default
        )
      ),
      numericInput(
        "forecast_horizon",
        label = tagList(
          "Weeks ahead",
          modal_info_link("modal_forecast_horizon")
        ),
        value = 4,
        min = 1,
        max = 6
      ),
      tags$hr(),
      uiOutput("forecast_setup_summary_ui"),
      strong("Models"),
      helpText("Tick the model configurations to forecast with. A combined forecast is built automatically when at least two non-baseline configurations succeed. Settings are shared with Test model performance: use the pencil to change settings, or the copy button to add a variant to test."),
      uiOutput("forecast_model_configs_ui"),
      tags$details(tags$summary("Save, load or reset model settings"),
        helpText("Saves the model configurations and their ticks only, to reuse later or share with colleagues. Data, dates and Advanced settings are not included."),
        downloadButton("download_model_settings", "Save settings (.json)", class = "btn-sm btn-outline-secondary"),
        fileInput("upload_model_settings", "Load settings", accept = ".json"),
        actionButton("reset_model_configs", "Reset to recommended settings", class = "btn-sm btn-outline-secondary")
      ),
      tags$hr(),
      tags$details(tags$summary("Advanced settings"),
      # Choices are filled in from the uploaded data (server/workflow.R).
      checkboxGroupInput(
        "excluded_seasons",
        label = "Seasons to leave out of training",
        choices = character(0)
      ),
      uiOutput("excluded_seasons_help_ui"),
      actionLink("exclude_pandemic_seasons", "Leave out the COVID-19 pandemic seasons"),
      tags$span(HTML(" &middot; ")),
      actionLink("exclude_no_seasons", "Use all seasons"),
      tags$hr(),
      checkboxInput("limit_growth", "Limit implausibly fast growth (recommended)", value = TRUE),
      helpText("Keeps each model's forecast range below the fastest week-to-week rises seen in your own data (99th percentile). Baseline models are left unchanged."),
      tags$hr(),
      selectInput(
        "forecast_output",
        label = "Forecast output",
        choices = c(
          "All" = "all",
          "Forecast week and later" = "horizon_gte_0"
        ),
        selected = "all"
      )
      ),
      # After the settings, so they are reviewed before every run.
      tags$hr(),
      div(class = "forecast-actions",
          actionButton("run_all_default_models", "Generate forecast", class = "btn-primary btn-lg w-100"),
          actionButton("view_forecast_results", "View results", class = "btn-outline-primary w-100 mt-2")
      ),
      uiOutput("run_all_status_ui")

    ), # end card
    tags$div(
      class = "data-tab-scroll-panel",
      card(
        card_header("Target Group"),
        layout_columns(
          col_widths = c(2, 8, 2),
          actionButton(
            "previous_data_target_group",
            NULL,
            icon = icon("chevron-left"),
            width = "100%"
          ),
          selectizeInput(
            "data_target_group_select",
            label = NULL,
            choices = NULL,
            width = "100%",
            options = list(
              placeholder = "Choose target group...",
              maxOptions = 12L
            )
          ),
          actionButton(
            "next_data_target_group",
            NULL,
            icon = icon("chevron-right"),
            width = "100%"
          )
        ),
        uiOutput("data_target_group_position_ui")
      ),
      card(
        card_header("Uploaded Time Series"),
        plotOutput("uploaded_time_series_plot", height = "380px")
      ),
      uiOutput("training_series_ui"),
      card(
        card_header("Respiratory Season Comparison"),
        plotOutput("uploaded_resp_season_plot", height = "380px")
      ),
      card(
        card_header("Data Preview"),
        DTOutput("data_preview", fill = FALSE)
      )
    )
  ) # end layout_columns
) # end nav_panel Data
