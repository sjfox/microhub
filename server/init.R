# Initialize app ==============================================================

# Plot PNGs are per session (no cross-user overwrites on a shared server) and
# live in the R temp dir, so they are cleaned up and never written into the app
# folder (read-only inside the signed macOS desktop bundle).
session_plot_dir <- file.path(tempdir(), paste0("plots-", session$token))
dir.create(session_plot_dir, recursive = TRUE, showWarnings = FALSE)
session$onSessionEnded(function() unlink(session_plot_dir, recursive = TRUE))

# Reactive values to store data and forecasts
rv <- reactiveValues(
  batch_running = FALSE,
  forecast_signature = NULL,
  raw_data = NULL,
  valid_data = NULL,
  pending_upload = NULL,
  active_upload_name = NULL,
  upload_status_message = NULL,
  quantiles_needed = c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99),
  baseline_regular = NULL,
  baseline_seasonal = NULL,
  baseline_opt = NULL,
  inla = NULL,
  valid_pop = NULL,
  copycat = NULL,
  calcopycat = NULL,
  fourcat = NULL,
  newgbqr = NULL,
  starima = NULL,
  ensemble = NULL,
  ensemble_members = NULL,
  ensemble_method = NULL,
  outside_models = list(),
  outside_model_validations = list(),
  last_outside_model_validation = NULL,
  neighbor_graph = NULL,
  neighbor_graph_validation = NULL,
  neighbor_graph_name = NULL,
  season_groups = NULL,
  season_groups_validation = NULL,
  season_groups_name = NULL,
  run_all_results = NULL,
)

# Disable action buttons initially
disable("run_baseline_regular")
disable("run_baseline_opt")
disable("run_baseline_seasonal")
disable("run_inla")
disable("inla_plot_download")
disable("run_copycat")
disable("copycat_plot_download")
disable("run_calcopycat")
disable("calcopycat_plot_download")
disable("run_fourcat")
disable("fourcat_plot_download")
disable("run_newgbqr")
disable("newgbqr_plot_download")
disable("run_starima")
disable("starima_plot_download")
disable("run_all_default_models")
disable("run_ensemble")
disable("ensemble_plot_download")
disable("download_results")
disable("download_plots_pdf")
disable("download_report_pdf")

# Disable use_population_data button initially
disable("use_population_column")

# Core reactives --------------------------------------------------------------

has_forecast_rows <- function(x) {
  !is.null(x) && NROW(x) > 0
}

get_reference_date_label <- function(x, fallback = Sys.Date()) {
  if (!is.null(x) && NROW(x) > 0 && "reference_date" %in% names(x)) {
    ref_date <- suppressWarnings(as.Date(x$reference_date[[1]]))
    if (!is.na(ref_date)) {
      return(format(ref_date, "%Y-%m-%d"))
    }
  }

  format(as.Date(fallback), "%Y-%m-%d")
}

has_forecasts_in_memory <- function(rv) {
  any(
    has_forecast_rows(rv$baseline_regular),
    has_forecast_rows(rv$baseline_seasonal),
    has_forecast_rows(rv$baseline_opt),
    has_forecast_rows(rv$inla),
    has_forecast_rows(rv$copycat),
    has_forecast_rows(rv$calcopycat),
    has_forecast_rows(rv$fourcat),
    has_forecast_rows(rv$newgbqr),
    has_forecast_rows(rv$starima),
    has_forecast_rows(rv$ensemble),
    length(rv$outside_models) > 0,
    length(rv$outside_model_validations) > 0,
    !is.null(rv$last_outside_model_validation)
  )
}

reset_forecast_state <- function(rv, session) {
  rv$forecast_signature <- NULL
  if (exists("download_models_seen", inherits = TRUE)) download_models_seen <<- NULL
  rv$baseline_regular <- NULL
  rv$baseline_seasonal <- NULL
  rv$baseline_opt <- NULL
  rv$inla <- NULL
  rv$copycat <- NULL
  rv$calcopycat <- NULL
  rv$fourcat <- NULL
  rv$newgbqr <- NULL
  rv$starima <- NULL
  rv$ensemble <- NULL
  rv$ensemble_members <- NULL
  rv$ensemble_method <- NULL
  rv$outside_models <- list()
  rv$outside_model_validations <- list()
  rv$last_outside_model_validation <- NULL
  # A new dataset can change the target group set entirely, so a graph
  # validated against the old groups is no longer trustworthy.
  rv$neighbor_graph <- NULL
  rv$neighbor_graph_validation <- NULL
  rv$neighbor_graph_name <- NULL
  # Same reasoning as the neighbor graph: a new dataset can change the target
  # group set, so an assignment validated against the old one is stale.
  rv$season_groups <- NULL
  rv$season_groups_validation <- NULL
  rv$season_groups_name <- NULL
  rv$run_all_results <- NULL

  output$baseline_regular_plots <- renderPlot(NULL)
  output$baseline_seasonal_plots <- renderPlot(NULL)
  output$baseline_opt_plots <- renderPlot(NULL)
  output$inla_plots <- renderPlot(NULL)
  output$copycat_plots <- renderPlot(NULL)
  output$calcopycat_plots <- renderPlot(NULL)
  output$fourcat_plots <- renderPlot(NULL)
  output$newgbqr_plots <- renderPlot(NULL)
  output$starima_plots <- renderPlot(NULL)
  output$ensemble_plots <- renderPlot(NULL)

  disable("baseline_regular_plot_download")
  disable("baseline_seasonal_plot_download")
  disable("baseline_opt_plot_download")
  disable("inla_plot_download")
  disable("copycat_plot_download")
  disable("calcopycat_plot_download")
  disable("fourcat_plot_download")
  disable("newgbqr_plot_download")
  disable("starima_plot_download")
  disable("run_all_default_models")
  disable("ensemble_plot_download")
  disable("download_plots_pdf")
  disable("download_report_pdf")
  disable("use_population_column")
  updateRadioButtons(session, "use_population_column", selected = "No")

  updateSelectizeInput(session, "ensemble_models", choices = NULL, selected = character(0), server = TRUE)
  updateSelectizeInput(session, "download_models", choices = NULL, selected = character(0), server = TRUE)
}

target_groups <- reactive({
  ## Pulls the list of target groups that will be forecasted and plotted
  req(rv$raw_data)
  rv$raw_data |> dplyr::distinct(target_group) |> dplyr::pull()
})

fcast_data <- reactive({
  ## Removes the appropriate weeks of data; primary data input for every model
  req(rv$raw_data, input$forecast_date, input$data_to_drop)
  out <- get_fcast_data(df = rv$raw_data,
                 forecast_date = input$forecast_date,
                 data_to_drop = input$data_to_drop,
                 excluded_seasons = as.integer(input$excluded_seasons),
                 zone = input$seasonality)
  if (length(input$excluded_seasons) > 0) {
    validate(need(
      dplyr::n_distinct(season_start_year(out$date, input$seasonality)) >= 2 &&
        dplyr::n_distinct(out$date) >= 52,
      "Too little data is left after leaving out the selected seasons: at least two seasons and 52 weeks are needed. Leave out fewer seasons."))
  }
  validate(need(dplyr::n_distinct(out$date) >= 52,
    "At least 52 weeks of data before the forecast date are needed."))
  out
})

plot_data <- reactive({
  ## Removes data before forecast week and notes what will be dropped; used for plotting
  req(rv$raw_data, input$forecast_date, input$data_to_drop)
  get_plot_data(df = rv$raw_data,
                forecast_date = input$forecast_date,
                data_to_drop = input$data_to_drop)
})

fcast_horizon <- reactive({
  ## Calculates how many weeks ahead need to be forecasted
  req(fcast_data(), input$forecast_date, input$forecast_horizon)
  validate(need(is_valid_weeks_ahead(input$forecast_horizon), weeks_ahead_message))
  get_fcast_horizon(fcast_horizon = input$forecast_horizon,
                    data_df = fcast_data(),
                    forecast_date = input$forecast_date)
})

overall_type <- reactive({
  req(rv$raw_data)
  check_overall_completeness(rv$raw_data)
})

data_type <- reactive({
  ## "count" (default, backward compatible) or "proportion" (value already
  ## expressed as a 0-1 fraction). Threaded into every fit_process_*() call
  ## and into format_forecasts()/build_ensemble() so output is clipped and
  ## rounded appropriately for the selected scale.
  input_or_default(input$data_type, "count")
})
