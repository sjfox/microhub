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

# A folder as the browser uploads it: each file's name, size and temporary
# path, plus its path inside the chosen folder.
upload_folder <- function(dir, top = "chosen") {
  rel <- list.files(dir, recursive = TRUE)
  list(files = data.frame(name = basename(rel), size = file.size(file.path(dir, rel)),
                          datapath = file.path(dir, rel), stringsAsFactors = FALSE),
       paths = file.path(top, rel))
}

test_that("a saved comparison opens from its unzipped folder, subfolders included", {
  data <- tibble(date = rep(as.Date("2026-01-03") + 7 * 0:8, 2), target_group = "Overall", value = rep(10:18, 2),
                 retrospective_group = rep(c("Flu", "RSV"), each = 9))
  runner <- list(baseline_regular = list(label = "Regular Baseline", run = function(train_data, horizon, quantiles_needed, seasonality, params) {
    tibble(horizon = 1L, target_group = "Overall", output_type = "quantile", output_type_id = "0.5", value = 15)
  }))
  result <- run_retrospective_forecasts(data, reference_dates = data$date[5:6], models = "baseline_regular",
    horizon = 1L, seasonality = "E", quantiles_needed = .5, output_dir = tempfile("comparison-"),
    runners = runner, auto_ensemble = FALSE, group_col = "retrospective_group")
  expect_true(any(grepl("/", list.files(result$output_dir, recursive = TRUE))))
  up <- upload_folder(result$output_dir)
  opened <- open_comparison_folder(up$files, up$paths)
  expect_setequal(list.files(opened, recursive = TRUE, pattern = "\\.csv$"),
                  list.files(result$output_dir, recursive = TRUE, pattern = "\\.csv$"))
  expect_true(file.exists(paste0(opened, ".zip")))
  loaded <- load_retrospective_run(opened)
  expect_setequal(unique(loaded$result$forecasts$retrospective_group), c("Flu", "RSV"))
  # Choosing the folder above the comparison works too.
  above <- open_comparison_folder(up$files, file.path("Downloads", up$paths))
  expect_true(file.exists(file.path(above, "retrospective_run_configs.csv")))
})

test_that("a chosen folder must hold one saved comparison, with safe paths", {
  dir <- tempfile("not-a-comparison-"); dir.create(dir)
  writeLines("hello", file.path(dir, "notes.csv"))
  up <- upload_folder(dir)
  expect_error(open_comparison_folder(up$files, up$paths), "comparison saved by MicroHub")
  up$paths <- "../escape/notes.csv"
  expect_error(open_comparison_folder(up$files, up$paths), "unsafe paths")
  # Paths that do not line up with the uploaded files are refused.
  expect_error(open_comparison_folder(up$files, c("a/notes.csv", "a/other.csv")), "could not be read")
})

test_that("a comparison saved by an older version is refused with a reason", {
  dir <- tempfile("old-"); dir.create(dir)
  readr::write_csv(tibble(date = as.Date("2026-01-03"), target_group = "Overall", value = 1),
                   file.path(dir, "retrospective_source_data.csv"))
  readr::write_csv(tibble(run_id = "a", model_id = "baseline_regular", model_label = "Regular Baseline",
                          run_label = "Regular Baseline (default)", parameter = NA, value = NA),
                   file.path(dir, "retrospective_run_configs.csv"))
  readr::write_csv(tibble(field = "horizon", value = "1"), file.path(dir, "retrospective_run_settings.csv"))
  expect_error(load_retrospective_run(dir), "older version of MicroHub")
})

test_that("a comparison saves its run settings and the data as uploaded", {
  data <- tibble(date = as.Date("2026-01-03") + 7 * 0:8, target_group = "Overall", value = 10:18)
  runner <- list(baseline_regular = list(label = "Regular Baseline", run = function(train_data, horizon, quantiles_needed, seasonality, params) {
    tibble(horizon = 1L, target_group = "Overall", output_type = "quantile", output_type_id = "0.5", value = 15)
  }))
  result <- run_retrospective_forecasts(retrospective_drop_incomplete_tail(data, 2L), reference_dates = data$date[5:6],
    models = "baseline_regular", horizon = 1L, seasonality = "B", quantiles_needed = .5,
    output_dir = tempfile("comparison-"), runners = runner, auto_ensemble = FALSE, data_to_drop = 2L, source_data = data)
  write_retrospective_safeguards(result$output_dir, list(growth_cap = TRUE, excluded_seasons = 2024L,
                                                         data_to_drop = 2L, country = "United States of America"))
  loaded <- load_retrospective_run(result$output_dir)
  expect_identical(loaded$result$safeguards$data_to_drop, 2L)
  expect_identical(loaded$result$safeguards$country, "United States of America")
  expect_identical(loaded$result$safeguards$excluded_seasons, 2024L)
  # The excluded weeks are kept in the saved data, so reopening excludes them again.
  expect_equal(nrow(readr::read_csv(loaded$source_data_path, show_col_types = FALSE)), nrow(data))
  expect_identical(weeks_to_drop_choice(2L), "2 week")
  expect_identical(weeks_to_drop_choice(1L), "1 week")
  expect_identical(weeks_to_drop_choice(0L), "0 weeks")
})
