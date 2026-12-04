source("app.R")
library(testthat)
testServer(server, {
  session$setInputs(forecast_date = as.Date("2024-09-25"), data_to_drop = "0 weeks", forecast_output = "all",
    country_select = "Paraguay", seasonality = "E", forecast_horizon = 4, data_type = "count",
    forecast_uncertainty_parameter = "default", use_population_column = "No", inla_interaction = "exchangeable",
    inla_seasonal = "shared", retrospective_models = "baseline_regular", retrospective_research = FALSE,
    retrospective_data_type = "count", retrospective_seasonality = "E", retrospective_horizon = 4)
  process_uploaded_data(list(name = "Paraguay-example.csv", datapath = file.path(getwd(), "data/microhub-template.csv")))
  session$flushReact()
  expect_true(rv$valid_data)
  # The template's last week (21 Sep 2024) is half-reported: the best guess
  # says so before any run, and notes the current setting differs.
  expect_match(output$incomplete_week_hint_ui$html, "Best guess: exclude 1 week")
  expect_match(output$incomplete_week_hint_ui$html, "21 Sep 2024")
  expect_match(output$incomplete_week_hint_ui$html, "Currently excluding 0 weeks")
  expect_match(output$forecast_weeks_ui$html, "Latest data used: week ending 21 Sep 2024. Forecasting weeks ending 28 Sep")
  session$setInputs(data_to_drop = "1 week")
  expect_no_match(output$incomplete_week_hint_ui$html, "Currently excluding")
  expect_match(output$forecast_weeks_ui$html, "week ending 21 Sep 2024 excluded")
  session$setInputs(data_to_drop = "0 weeks")
  run_baseline_regular_model(show_progress = FALSE)
  expect_true(forecasts_current())
  expect_gt(nrow(rv$baseline_regular), 0)
  original <- rv$baseline_regular
  session$setInputs(forecast_horizon = 3)
  expect_false(forecasts_current())
  expect_identical(original, rv$baseline_regular)
  expect_error(combined_results(), class = "shiny.silent.error")
  run_baseline_regular_model(show_progress = FALSE)
  expect_true(forecasts_current())
  expect_equal(max(rv$baseline_regular$horizon), 2)
  # The Results plot download must produce a PNG for the model on screen.
  session$setInputs(forecast_result_model = "Regular Baseline")
  png_path <- output$ensemble_plot_download
  expect_true(file.exists(png_path))
  expect_identical(readBin(png_path, "raw", 4), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  # Plots are written per session in the temp dir, never into the app folder.
  expect_true(startsWith(normalizePath(session_plot_dir), normalizePath(tempdir())))
  expect_false(dir.exists(file.path(getwd(), "figures", basename(session_plot_dir))))
  # Liveness check must not kill the process it inspects.
  expect_true(comparison_worker_alive(Sys.getpid()))
  expect_false(comparison_worker_alive(999999L))
  # Changing the data scale must never reinterpret or export previous forecasts.
  session$setInputs(data_type = "proportion")
  expect_false(forecasts_current())
  expect_error(combined_results(), class = "shiny.silent.error")
  session$setInputs(data_type = "count")
  # Regression: selecting zero models must not fall back to running everything.
  session$setInputs(run_all_models = character())
  expect_null(run_default_model_suite())
  expect_true(is.null(rv$run_all_results))
  # Batch entry points must use exactly the same visible INFLAenza settings.
  suite_env <- environment(run_default_model_suite)
  spy <- function(forecast_uncertainty = input$forecast_uncertainty_parameter,
                  interaction = input$inla_interaction, seasonal = input$inla_seasonal,
                  show_progress = TRUE) {
    captured_settings <<- list(uncertainty = forecast_uncertainty, interaction = interaction, seasonal = seasonal)
  }
  environment(spy) <- suite_env
  assign("captured_settings", NULL, envir = suite_env)
  assign("run_inla_model", spy, envir = suite_env)
  session$setInputs(run_all_models = "inla", forecast_uncertainty_parameter = "small",
    inla_interaction = "iid_main", inla_seasonal = "target_group")
  run_default_model_suite()
  expect_identical(get("captured_settings", envir = suite_env),
    list(uncertainty = "small", interaction = "iid_main", seasonal = "target_group"))
  expect_equal(rv$run_all_results$status[1], "Complete")
  expect_equal(rv$run_all_results$status[2], "Not available")

  # A reopened stopped project retains its partial status and requested dates.
  result <- run_retrospective_forecasts(rv$raw_data, reference_dates = sort(unique(rv$raw_data$date))[140:141],
    models = "baseline_regular", horizon = 1L, seasonality = "E", quantiles_needed = rv$quantiles_needed,
    output_dir = tempfile("reopen-comparison-"), auto_ensemble = FALSE)
  readr::write_csv(data.frame(reference_date = sort(unique(rv$raw_data$date))[140:142], status = "stopped"),
    file.path(result$output_dir, "comparison_completion.csv"))
  process_retrospective_load(result$output_dir)
  expect_true(comparison_job$cancelled)
  expect_true(retrospective$time_period_stale)
  expect_match(comparison_job$message, "incomplete")
  expect_gt(nrow(retrospective$result$forecasts), 0)

  # Saved comparisons record their safeguards and reopen with them.
  session$setInputs(limit_growth = TRUE, excluded_seasons = character(0))
  same <- run_retrospective_forecasts(rv$raw_data, reference_dates = sort(unique(rv$raw_data$date))[140],
    models = "baseline_regular", horizon = 1L, seasonality = "E", quantiles_needed = rv$quantiles_needed,
    output_dir = tempfile("safeguard-comparison-"), auto_ensemble = FALSE)
  write_retrospective_safeguards(same$output_dir, list(growth_cap = TRUE, excluded_seasons = integer()))
  process_retrospective_load(same$output_dir)
  expect_true(retrospective$result$safeguards$growth_cap)
  expect_true(retrospective$result$safeguards$recorded)
  expect_false(retrospective$time_period_stale)
  # Different safeguards: reviewable, but the next run starts fresh.
  write_retrospective_safeguards(same$output_dir, list(growth_cap = TRUE, excluded_seasons = 2022L))
  process_retrospective_load(same$output_dir)
  expect_equal(retrospective$result$safeguards$excluded_seasons, 2022L)
  expect_true(retrospective$time_period_stale)
  session$setInputs(excluded_seasons = "2022")
  process_retrospective_load(same$output_dir)
  expect_false(retrospective$time_period_stale)
  session$flushReact()
  expect_match(output$comparison_safeguards_ui$html, "seasons left out of training: 2022")
  # A comparison saved with the short-lived start date opens but reruns fresh.
  settings_path <- file.path(same$output_dir, "retrospective_run_settings.csv")
  legacy <- readr::read_csv(settings_path, show_col_types = FALSE, col_types = readr::cols(.default = "c"))
  legacy <- dplyr::bind_rows(legacy[!legacy$field %in% "excluded_seasons", ],
                             tibble::tibble(field = "data_start_date", value = "2023-01-01"))
  readr::write_csv(legacy, settings_path)
  process_retrospective_load(same$output_dir)
  expect_true(retrospective$time_period_stale)

  # Leaving out a season: the picker lists past seasons, models train on the
  # joined series, and forecasts land on the same real weeks.
  session$setInputs(excluded_seasons = character(0), forecast_horizon = 4, data_type = "count",
    run_all_models = setdiff(run_all_default_model_choices, "ensemble"))
  session$flushReact()
  expect_equal(removable_training_seasons()$label, c("2021", "2022", "2023"))
  full_data <- fcast_data()
  run_default_model_suite()
  dates_all <- sort(unique(combined_results()$target_end_date))
  session$setInputs(excluded_seasons = "2022")
  expect_false(forecasts_current())
  trimmed <- fcast_data()
  expect_equal(attr(trimmed, "removed_seasons"), 2022L)
  expect_equal(max(trimmed$date), max(full_data$date))
  expect_true(all(diff(sort(unique(trimmed$date))) == 7))
  run_default_model_suite()
  expect_true(all(rv$run_all_results$status == "Complete"))
  expect_equal(sort(unique(combined_results()$target_end_date)), dates_all)
  session$flushReact()
  expect_match(output$training_series_ui$html, "Training series after leaving out seasons")
  # Too much left out is refused with a plain message.
  session$setInputs(excluded_seasons = c("2021", "2022", "2023"))
  expect_error(fcast_data(), "at least two seasons")
  session$setInputs(excluded_seasons = character(0))

  # Comparisons skip forecast dates inside a left-out season and train later
  # dates on the joined series.
  ref <- as.Date(c("2022-07-02", "2023-07-01", "2024-06-29"))
  skip <- run_retrospective_forecasts(rv$raw_data, reference_dates = ref,
    models = c("baseline_regular", "inla"), horizon = 2L, seasonality = "E", quantiles_needed = rv$quantiles_needed,
    output_dir = tempfile("season-comparison-"), auto_ensemble = FALSE, excluded_seasons = 2022L)
  expect_equal(sort(unique(as.Date(skip$successes$reference_date))), ref[2:3])
  expect_equal(nrow(skip$failures), 0)
})
cat("WORKFLOW SMOKE PASSED\n")
