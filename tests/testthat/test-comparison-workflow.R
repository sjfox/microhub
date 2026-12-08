source(test_path("../../R/comparison_archive.R"))

test_that("a stopped comparison preserves the completed fit and can reopen its archive", {
  data <- tibble(date = as.Date("2026-01-03") + 7 * 0:8, target_group = "Overall", value = 10:18)
  calls <- 0L
  runner <- list(baseline_regular = list(label = "Regular Baseline", run = function(train_data, horizon, quantiles_needed, seasonality, params) {
    calls <<- calls + 1L
    tibble(horizon = 1L, target_group = "Overall", output_type = "quantile", output_type_id = "0.5", value = 15)
  }))
  old <- options(microhub.cancel_requested = function() calls >= 1L)
  on.exit(options(old), add = TRUE)
  result <- run_retrospective_forecasts(data, reference_dates = data$date[5:8], models = "baseline_regular",
    horizon = 1L, seasonality = "E", quantiles_needed = .5, output_dir = tempfile("comparison-"),
    runners = runner, auto_ensemble = FALSE)
  expect_equal(calls, 1L)
  expect_equal(nrow(result$forecasts), 1L)
  expect_true(file.exists(result$zip_path))
  opened <- open_comparison_archive(result$zip_path)
  loaded <- load_retrospective_run(opened)
  expect_equal(nrow(loaded$result$forecasts), 1L)
  expect_equal(loaded$result$forecasts$value, 15)
})

test_that("archives without comparison data are rejected", {
  dir <- tempfile("invalid-archive-")
  dir.create(dir)
  writeLines("hello", file.path(dir, "unrelated.csv"))
  archive <- write_retrospective_zip(dir)
  expect_error(open_comparison_archive(archive), "comparison ZIP")
})

test_that("simple score summaries retain comparator, coverage, and sample size", {
  scores <- tibble(model = "Baseline", mean_wis = 1, mean_relative_wis = 1,
    mean_log_wis = .1, mean_relative_log_wis = 1, coverage_50 = .5, coverage_95 = .95, n_forecast_targets = 10L)
  table <- retrospective_score_summary_table(scores, detailed = FALSE)
  expect_true(all(c("Model", "Relative WIS", "95% coverage (target 95%)", "Forecasts scored") %in% names(table$x$data)))
  expect_false("Log WIS" %in% names(table$x$data))
})

test_that("a saved comparison includes a model settings file Load settings can read", {
  data <- tibble(date = as.Date("2026-01-03") + 7 * 0:8, target_group = "Overall", value = 10:18)
  runner <- list(baseline_regular = list(label = "Regular Baseline", run = function(train_data, horizon, quantiles_needed, seasonality, params) {
    tibble(horizon = 1L, target_group = "Overall", output_type = "quantile", output_type_id = "0.5", value = 15)
  }))
  result <- run_retrospective_forecasts(data, reference_dates = data$date[5:6], models = "baseline_regular",
    horizon = 1L, seasonality = "E", quantiles_needed = .5, output_dir = tempfile("comparison-"),
    runners = runner, auto_ensemble = FALSE)
  expect_true(COMPARISON_MODEL_SETTINGS_FILE %in% zip::zip_list(result$zip_path)$filename)
  configs <- model_configs_from_json(readLines(file.path(result$output_dir, COMPARISON_MODEL_SETTINGS_FILE)))
  expect_equal(configs$model_id, "baseline_regular")
  expect_true(configs$compare)
  expect_false(configs$forecast)
  # A folder without model configurations still zips, just without the file.
  dir <- tempfile("no-configs-")
  dir.create(dir)
  writeLines("hello", file.path(dir, "unrelated.csv"))
  expect_false(COMPARISON_MODEL_SETTINGS_FILE %in% zip::zip_list(write_retrospective_zip(dir))$filename)
})
