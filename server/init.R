# Initialize app ==============================================================

# Plot PNGs are per session (no cross-user overwrites on a shared server) and
# live in the R temp dir, so they are cleaned up and never written into the app
# folder (read-only inside the signed macOS desktop bundle).
session_plot_dir <- file.path(tempdir(), paste0("plots-", session$token))
dir.create(session_plot_dir, recursive = TRUE, showWarnings = FALSE)
session$onSessionEnded(function() unlink(session_plot_dir, recursive = TRUE))

# The page's state: the shared fields (R/workflow_state.R) plus its forecasts.
rv <- new_workflow_state(
  batch_running = FALSE,
  forecast_signature = NULL,
  quantiles_needed = c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99),
  # Weekly forecasts, one entry per model configuration id (server/model_runs.R).
  model_results = list(),
  # Which configuration each Research model plot shows (model id -> name).
  research_plot_label = list(),
  # Configuration ids the last Generate forecast ran.
  last_generate_ids = NULL,
  ensemble = NULL,
  ensemble_members = NULL,
  ensemble_method = NULL,
  outside_models = list(),
  outside_model_validations = list(),
  last_outside_model_validation = NULL,
  run_all_results = NULL
)

# Disable action buttons initially: each model's Run and plot download
# (one per model in the catalog), then the shared ones.
for (model_id in names(model_catalog())) {
  disable(paste0("run_", model_id))
  disable(paste0(model_id, "_plot_download"))
}
disable("run_all_default_models")
disable("run_ensemble")
disable("ensemble_plot_download")
disable("download_results")
disable("download_plots_pdf")
disable("download_report_pdf")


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
    any(vapply(rv$model_results, has_forecast_rows, logical(1))),
    has_forecast_rows(rv$ensemble),
    length(rv$outside_models) > 0,
    length(rv$outside_model_validations) > 0,
    !is.null(rv$last_outside_model_validation)
  )
}

reset_forecast_state <- function(rv, session) {
  rv$forecast_signature <- NULL
  if (exists("download_models_seen", inherits = TRUE)) download_models_seen <<- NULL
  rv$model_results <- list()
  rv$research_plot_label <- list()
  rv$last_generate_ids <- NULL
  rv$ensemble <- NULL
  rv$ensemble_members <- NULL
  rv$ensemble_method <- NULL
  rv$outside_models <- list()
  rv$outside_model_validations <- list()
  rv$last_outside_model_validation <- NULL
  # A new dataset can change the target groups, so files checked against the
  # old ones no longer apply (server/inla_files.R).
  clear_inla_files(rv)
  rv$run_all_results <- NULL

  clear_research_plots()
  output$ensemble_plots <- renderPlot(NULL)

  disable("run_all_default_models")
  disable("ensemble_plot_download")
  disable("download_plots_pdf")
  disable("download_report_pdf")

  updateSelectizeInput(session, "ensemble_models", choices = NULL, selected = character(0), server = TRUE)
  updateSelectizeInput(session, "download_models", choices = NULL, selected = character(0), server = TRUE)
}

target_groups <- reactive({
  ## The target groups in the data (across datasets, when there are several)
  req(rv$raw_data)
  rv$raw_data |> dplyr::distinct(target_group) |> dplyr::pull()
})

# Each dataset with its settings (dataset_runs(), server/data_setup.R): one
# entry, with the page's own country and data type, when the file has no
# datasets. forecast_datasets is set up in server/data_upload.R.
forecast_runs <- reactive({
  req(rv$raw_data)
  dataset_runs(rv$raw_data, forecast_datasets, input$country_select, input$seasonality, data_type())
})

# One dataset's training data: the weeks before the forecast date, minus the
# recent weeks and seasons left out (under that dataset's seasonal zone).
fcast_data_for <- function(run) {
  req(run$data, input$forecast_date, input$data_to_drop)
  out <- get_fcast_data(df = run$data,
                 forecast_date = input$forecast_date,
                 data_to_drop = input$data_to_drop,
                 excluded_seasons = as.integer(input$excluded_seasons),
                 zone = run$zone)
  where <- if (is.null(run$name)) "" else paste0(" (dataset ", run$name, ")")
  if (length(input$excluded_seasons) > 0) {
    validate(need(
      dplyr::n_distinct(season_start_year(out$date, run$zone)) >= 2 &&
        dplyr::n_distinct(out$date) >= 52,
      paste0("Too little data is left after leaving out the selected seasons", where,
             ": at least two seasons and 52 weeks are needed. Leave out fewer seasons.")))
  }
  validate(need(dplyr::n_distinct(out$date) >= 52,
    paste0("At least 52 weeks of data before the forecast date are needed", where, ".")))
  out
}

# Every dataset's training data together, with the dataset column when there
# are datasets: the primary data input for every model.
fcast_data <- reactive({
  dplyr::bind_rows(lapply(forecast_runs(), function(run) {
    out <- fcast_data_for(run)
    if (is.null(run$name)) out else dplyr::mutate(out, !!DATASET_COL := run$name, .before = 1)
  }))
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
  ## "count" (default) or "proportion" (value already expressed as a 0-1
  ## fraction), for data without datasets. Threaded into every
  ## fit_process_*() call and into format_forecasts()/build_ensemble() so
  ## output is clipped and rounded appropriately for the selected scale.
  input_or_default(input$data_type, "count")
})

# The data type of each dataset (a named list), or the page's one.
forecast_data_types <- reactive({
  runs <- forecast_runs()
  if (is.null(runs[[1]]$name)) return(data_type())
  stats::setNames(lapply(runs, `[[`, "data_type"), vapply(runs, `[[`, character(1), "name"))
})
