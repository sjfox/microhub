nav_panel(
  title = "3. Export", value = "export",
  # Same layout as Test model performance's 3. Export: an intro line, then
  # the results themselves on the left and plots/settings on the right.
  tags$p(class = "workflow-intro", "Download the forecasts, plots and the model settings used."),
  layout_columns(
    col_widths = c(6, 6),
    card(
      class = "app-card",
      card_header("Forecast data"),
      tags$p(
        class = "plot-helper-text",
        "Choose which forecasts to include and how to package them, then download."
      ),
      selectizeInput(
        "download_models",
        "Models to include:",
        choices = NULL,
        selected = NULL,
        multiple = TRUE,
        options = list(
          plugins = list("remove_button"),
          placeholder = "Run models to populate this list"
        )
      ),
      selectInput(
        "download_format",
        "File format:",
        choices = c("CSV" = "csv", "Parquet" = "parquet"),
        selected = "csv"
      ),
      radioButtons(
        "download_packaging",
        "Download as:",
        choices = c(
          "Single combined file" = "single",
          "Separate file per model (.zip)" = "individual",
          "Forecast hub submission files (.zip)" = "hub"
        ),
        selected = "single"
      ),
      conditionalPanel(
        "input.download_packaging == 'hub'",
        tags$p(
          class = "plot-helper-text",
          "Creates one CSV per model in the standard hub format (file name: date-team-model.csv), keeping only this week and later. Each target group is written as the location, so name your groups with the hub's location codes."
        ),
        textInput("hub_team", "Team name (short, no spaces):", value = "MicroHub"),
        textInput("hub_target", "Target name used by the hub:", value = "wk inc", placeholder = "e.g. wk inc flu hosp")
      ),
      downloadButton(
        "download_results",
        "Download forecast data",
        class = "btn-primary"
      ),
      tags$details(
        class = "mt-3",
        tags$summary("Preview forecast data"),
        DTOutput("results_preview", fill = FALSE)
      )
    ),
    card(
      class = "app-card",
      card_header("Plots and settings"),
      tags$p("One PDF with every forecast plot from 2. Results: a page for each model, with up to 6 target groups on a page."),
      downloadButton("download_plots_pdf", "Download plots (.pdf)", class = "btn-primary"),
      # The PDF report (R/report.R, output$download_report_pdf in
      # server/download.R) is hidden for now: it mostly repeated the plots PDF.
      # To bring it back, restore these controls:
      #   tags$p("A short report of the combined forecast: for each target group, the forecast plot and a table of the most likely values and ranges. Needs a combined forecast."),
      #   selectInput("report_language", "Report language:",
      #               choices = c("English" = "en", "Español" = "es", "Português" = "pt"), selected = "en"),
      #   downloadButton("download_report_pdf", "Download report (.pdf)", class = "btn-primary"),
      tags$hr(),
      tags$p("The settings of every model version in these forecasts. Load it later with Load settings, on either page, to run the same versions again."),
      downloadButton("download_model_settings_used", "Model settings used (.json)")
    )
  ),
  card(
    class = "app-card",
    card_header("Keep this week's forecast"),
    tags$p("One .zip with the data file you used, every forecast (each model and the combined forecast), the model settings and the run's settings. ",
           "Keep one each week: at the end of the season you can score your real forecasts against the final data, the only true test of how they did in real time."),
    downloadButton("download_weekly_archive", "Save this week's forecast (.zip)", class = "btn-primary")
  )
) # end nav_panel Download
