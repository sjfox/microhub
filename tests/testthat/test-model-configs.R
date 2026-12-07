# Shared model configurations (R/model_configs.R)

test_that("the catalog lists every comparison model and keeps the legacy spec shape", {
  catalog <- model_catalog()
  expect_setequal(names(catalog), c(unname(retrospective_model_choices), "pargbqr"))
  specs <- retrospective_parameter_specs()
  for (model_id in names(catalog)) {
    expect_identical(names(specs[[model_id]]), names(catalog[[model_id]]$params))
    for (nm in names(catalog[[model_id]]$params)) {
      spec <- catalog[[model_id]]$params[[nm]]
      expect_true(spec$type %in% c("numeric", "choice", "logical"), info = paste(model_id, nm))
      expect_true(nzchar(spec$label) && nzchar(spec$short), info = paste(model_id, nm))
      if (!identical(catalog[[model_id]]$kind, "legacy")) expect_true(nzchar(spec$help %||% ""), info = paste(model_id, nm))
      if (identical(spec$type, "choice")) expect_true(spec$default %in% spec$choices, info = paste(model_id, nm))
      if (identical(spec$type, "numeric")) expect_true(spec$default >= spec$min && spec$default <= spec$max)
      # Every setting builds a widget in both editor modes.
      expect_s3_class(retrospective_parameter_input_widget(paste0("x_", nm), spec), "shiny.tag")
    }
  }
  # The population default still follows the data for older callers.
  expect_false(retrospective_parameter_specs(FALSE)$inla$use_offset$default)
  expect_true(retrospective_parameter_specs(TRUE)$inla$use_offset$default)
})

test_that("default configurations are one per standard model, ticked for both uses", {
  configs <- default_model_configs()
  expect_identical(configs$model_id, c("baseline_regular", "baseline_seasonal", "baseline_opt",
                                       "inla", "calcopycat", "newgbqr", "starima"))
  expect_identical(configs$label, c("Regular Baseline", "Seasonal Baseline", "Optimal Baseline",
                                    "INFLAenza", "Copycat", "flexGBQR", "STArima"))
  expect_true(all(configs$forecast) && all(configs$compare))
  expect_false(anyDuplicated(configs$id) > 0)
  # Same defaults the old Research controls used.
  expect_identical(configs$params[[which(configs$model_id == "starima")]]$fourier_k, "3")
  expect_identical(configs$params[[which(configs$model_id == "newgbqr")]]$fit_method, "fast")
  expect_identical(configs$params[[which(configs$model_id == "calcopycat")]]$recent_weeks_touse, 12L)
  expect_true(configs$params[[which(configs$model_id == "inla")]]$use_offset)
})

test_that("a configuration's id is its model and settings, whatever order or type they arrive in", {
  a <- model_config_key("calcopycat", list(recent_weeks_touse = 8, share_groups = TRUE))
  b <- model_config_key("calcopycat", list(share_groups = "true", recent_weeks_touse = 8L))
  expect_identical(a, b)
  expect_false(identical(a, model_config_key("calcopycat", list(recent_weeks_touse = 9))))
  expect_identical(model_config_key("starima"), new_model_config("starima")$id)
  expect_error(model_config_key("starima", list(fourier_k = "9")), "must be one of")
  expect_error(model_config_key("nope"), "Unknown model")
})

test_that("names and summaries read as plain language", {
  expect_identical(model_config_auto_label("starima", list(fourier_k = "5")), "STArima (K: 5)")
  expect_identical(model_config_auto_label("starima", list()), "STArima")
  expect_identical(model_config_auto_label("inla", list(forecast_uncertainty = "tiny")), "INFLAenza (Trend change: Steady)")
  expect_identical(model_config_auto_label("calcopycat", list(share_groups = FALSE, level_matching = TRUE)),
                   "Copycat (Shared groups off · Season size)")
  expect_identical(model_config_summary("baseline_regular", list()), "No settings")
  expect_match(model_config_summary("newgbqr", list()), "Speed: Quick")
  expect_match(model_config_summary("starima", list(fourier_k = "auto")), "K: Choose for each group")
  expect_identical(model_config_summary("starima", list(), only_changed = TRUE), "")
})

test_that("label rules keep results, exports and baseline detection unambiguous", {
  configs <- default_model_configs()
  expect_null(model_config_label_problem("STArima fast", "starima", configs))
  expect_match(model_config_label_problem("", "starima", configs), "name")
  expect_match(model_config_label_problem("Ensemble", "starima", configs), "reserved")
  expect_match(model_config_label_problem("INFLAenza", "starima", configs), "another model")
  expect_match(model_config_label_problem("STArima", "starima", configs), "already called")
  expect_null(model_config_label_problem("STArima", "starima", configs, exclude_id = configs$id[configs$model_id == "starima"]))
  expect_match(model_config_label_problem("STArima baseline", "starima", configs), "Only baseline")
  expect_match(model_config_label_problem("Seasonal curve", "baseline_seasonal", configs), "keep \"Baseline\"")
  expect_match(model_config_label_problem(strrep("a", 81), "starima", configs), "80")
  expect_identical(model_config_unique_label("STArima", "starima", configs), "STArima 2")
  # Labels the app generates always pass the baseline rule used by the
  # comparison engine and the ensemble.
  seasonal <- new_model_config("baseline_seasonal", list(follow_current_level = TRUE))
  expect_true(is_retrospective_baseline_model(seasonal$label))
  expect_false(is_retrospective_baseline_model(new_model_config("starima", list(fourier_k = "2"))$label))
})

test_that("adding, editing, ticking and removing configurations", {
  configs <- default_model_configs()
  added <- add_model_configs(configs, dplyr::bind_rows(
    new_model_config("starima", list(fourier_k = "5"), forecast = FALSE),
    new_model_config("starima", list(fourier_k = "3"))))
  expect_length(added$added, 1)
  expect_identical(added$duplicates, "STArima")
  configs <- added$configs
  k5 <- configs$id[configs$label == "STArima (K: 5)"]
  expect_false(configs$forecast[configs$id == k5])

  # Edit: a generated name follows the settings; a typed one stays.
  edited <- update_model_config(configs, k5, list(fourier_k = "4"))
  expect_true("STArima (K: 4)" %in% edited$label)
  expect_false(k5 %in% edited$id)
  expect_identical(which(edited$label == "STArima (K: 4)"), which(configs$id == k5))
  renamed <- update_model_config(configs, k5, list(fourier_k = "5"), label = "Sharp seasons")
  expect_identical(update_model_config(renamed, k5, list(fourier_k = "6"))$label[which(configs$id == k5)], "Sharp seasons")
  expect_error(update_model_config(configs, k5, list(fourier_k = "3")), "same as \"STArima\"")
  expect_error(update_model_config(configs, k5, list(fourier_k = "5"), label = "INFLAenza"), "another model")
  expect_error(update_model_config(configs, "gone", list()), "no longer exists")

  ticked <- set_model_config_flag(configs, k5, "forecast", TRUE)
  expect_true(ticked$forecast[ticked$id == k5])
  expect_error(set_model_config_flag(configs, k5, "other", TRUE))
  expect_false(k5 %in% remove_model_config(configs, k5)$id)
})

test_that("testing several values expands to one configuration per combination", {
  grid <- expand_model_config_grid("newgbqr", list(fit_method = c("fast", "full"), num_bags = c(20, 50, 50)))
  expect_length(grid, 4)
  expect_setequal(vapply(grid, function(p) paste(p$fit_method, p$num_bags), ""),
                  c("fast 20", "full 20", "fast 50", "full 50"))
  expect_true(all(vapply(grid, function(p) p$nrounds == 100L, logical(1))))
  expect_length(expand_model_config_grid("starima", list()), 1)
  expect_error(expand_model_config_grid("starima", list(fourier_k = character())), "at least one value")
  expect_error(expand_model_config_grid("calcopycat", list(recent_weeks_touse = 3:30)), "limit is 24")
  expect_error(expand_model_config_grid("calcopycat", list(recent_weeks_touse = c(2, 4))), "at least 3")
  expect_equal(parse_model_param_values(model_catalog()$calcopycat$params$recent_weeks_touse, " 4, 8,12 "), c(4, 8, 12))
  expect_error(parse_model_param_values(model_catalog()$calcopycat$params$recent_weeks_touse, "4, eight"), "whole numbers")
})

test_that("configurations convert to and from the comparison engine's run configs", {
  configs <- add_model_configs(default_model_configs(), new_model_config("starima", list(fourier_k = "5"), compare = FALSE))$configs
  configs$compare[configs$model_id == "copycat"] <- FALSE
  run_configs <- model_configs_as_run_configs(configs, "compare")
  expect_identical(run_configs$run_label, default_model_configs()$label)
  expect_identical(nrow(model_configs_as_run_configs(configs, "all")), 8L)
  expect_identical(nrow(model_configs_as_run_configs(configs[0, ], "compare")), 0L)
  expect_silent(retrospective_validate_run_configs(run_configs, has_population = TRUE))

  # A saved comparison from an older version: index-suffixed ids, a legacy
  # model and one this version no longer has.
  saved <- tibble::tibble(
    run_id = c("starima__fourier_k_5__3", "pargbqr__x__1", "copycat__default__2"),
    model_id = c("starima", "pargbqr", "copycat"), model_label = c("STArima", "parGBQR", "Copycat"),
    run_label = c("STArima K5", "parGBQR", "Spline Copycat (legacy)"),
    params = list(list(fourier_k = "5"), list(num_bags = 20), list()))
  back <- model_configs_from_run_configs(saved)
  expect_identical(back$model_id, c("starima", "pargbqr"))
  expect_true(all(back$compare) && !any(back$forecast))

  merged <- merge_comparison_configs(configs, saved)
  expect_identical(sum(merged$compare), 2L)
  # The saved STArima K5 matched the existing configuration by settings.
  expect_identical(merged$label[merged$id == model_config_key("starima", list(fourier_k = "5"))], "STArima (K: 5)")
  expect_identical(merged$forecast, c(configs$forecast, FALSE))

  aligned <- align_run_ids_with_result(model_configs_as_run_configs(merged, "compare"), saved)
  expect_true(all(c("starima__fourier_k_5__3", "pargbqr__x__1") %in% aligned$run_id))
})

test_that("settings files round-trip and reject anything else", {
  configs <- add_model_configs(default_model_configs(), dplyr::bind_rows(
    new_model_config("inla", list(forecast_uncertainty = "tiny", interaction = "iid"), label = "INFLAenza steady", forecast = FALSE),
    new_model_config("newgbqr", list(num_bags = 20, fit_method = "full"))))$configs
  json <- model_configs_to_json(configs)
  back <- model_configs_from_json(json)
  expect_identical(back$id, configs$id)
  expect_identical(back$label, configs$label)
  expect_identical(back$forecast, configs$forecast)
  expect_identical(back$params, configs$params)
  expect_error(model_configs_from_json("{\"a\": 1}"), "not a MicroHub model settings file")
  expect_error(model_configs_from_json("not json"), "not a MicroHub")
  expect_error(model_configs_from_json('{"microhub_model_settings": 1, "configurations": []}'), "no configurations")
  bad_model <- '{"microhub_model_settings": 1, "configurations": [{"model": "magic", "name": "x", "settings": {}}]}'
  expect_error(model_configs_from_json(bad_model), "unknown model")
  bad_value <- '{"microhub_model_settings": 1, "configurations": [{"model": "starima", "name": "S", "settings": {"fourier_k": "9"}}]}'
  expect_error(model_configs_from_json(bad_value), "STArima: fourier_k must be one of")
  bad_name <- '{"microhub_model_settings": 1, "configurations": [{"model": "starima", "name": "Ensemble", "settings": {}}]}'
  expect_error(model_configs_from_json(bad_name), "reserved")
})

test_that("a loaded settings file can replace the list or be added to it", {
  current <- default_model_configs()
  current$compare[current$model_id == "starima"] <- FALSE
  k5 <- new_model_config("starima", list(fourier_k = "5"), forecast = TRUE, compare = FALSE)
  loaded <- model_configs_from_json(model_configs_to_json(dplyr::bind_rows(
    new_model_config("starima", forecast = FALSE, compare = FALSE), k5)))

  replaced <- apply_loaded_model_configs(current, loaded, "replace")
  expect_identical(replaced$configs$id, loaded$id)
  expect_false(any(replaced$configs$compare))

  added <- apply_loaded_model_configs(current, loaded, "add")
  expect_identical(nrow(added$configs), nrow(current) + 1L)
  expect_identical(added$added, k5$id)
  expect_identical(added$duplicates, "STArima")
  # the existing STArima keeps its own ticks; the new variant sits next to it
  expect_false(added$configs$compare[added$configs$label == "STArima"])
  expect_identical(which(added$configs$id == k5$id), which(added$configs$label == "STArima") + 1L)

  # from Compare past performance: every loaded configuration is ticked for Compare,
  # including one already in the list, and nothing else changes
  from_compare <- apply_loaded_model_configs(current, loaded, "add", tick_compare = TRUE)
  starimas <- from_compare$configs[from_compare$configs$model_id == "starima", ]
  expect_true(all(starimas$compare))
  others <- from_compare$configs[from_compare$configs$model_id != "starima", ]
  expect_identical(others$compare, current$compare[current$model_id != "starima"])
  expect_true(all(apply_loaded_model_configs(current, loaded, "replace", tick_compare = TRUE)$configs$compare))
})

test_that("the best configuration of each model is picked by relative WIS, pooled over groups", {
  run_configs <- model_configs_as_run_configs(add_model_configs(default_model_configs(), dplyr::bind_rows(
    new_model_config("starima", list(fourier_k = "5")), new_model_config("starima", list(fourier_k = "2"))))$configs, "all")
  scores <- tibble::tibble(
    retrospective_group = rep(c("A", "B"), each = 4),
    model = rep(c("STArima", "STArima (K: 5)", "STArima (K: 2)", "Ensemble"), 2),
    mean_wis = 1, mean_relative_wis = c(0.9, 0.8, 1.2, 0.5, 0.9, 1.1, 0.7, 0.5),
    n_forecast_targets = c(10, 10, 10, 10, 30, 30, 30, 30))
  best <- best_config_per_model(scores, run_configs)
  # A: K5 best; B (three times the forecasts): K2 best. Pooled: STArima 0.9,
  # K5 1.025, K2 0.825.
  expect_identical(best$run_label, "STArima (K: 2)")
  no_reference <- dplyr::mutate(scores, mean_relative_wis = NA_real_, mean_wis = c(3, 2, 1, 0, 3, 2, 1, 0))
  expect_identical(best_config_per_model(no_reference, run_configs)$run_label, "STArima (K: 2)")
  expect_identical(nrow(best_config_per_model(scores[0, ], run_configs)), 0L)

  configs <- add_model_configs(default_model_configs(), new_model_config("starima", list(fourier_k = "5")))$configs
  used <- use_best_configs_for_forecast(configs, best, run_configs)
  expect_identical(used$label[used$forecast & used$model_id == "starima"], "STArima (K: 2)")
  expect_true(all(used$forecast[used$model_id != "starima"]))
})

test_that("fit_model_config passes every setting through to the model's fitting function", {
  calls <- new.env()
  fitters <- c("fit_process_baseline_flat", "fit_process_baseline_seasonal", "fit_process_inla",
               "fit_process_calcopycat", "fit_process_flexgbqr", "fit_process_pargbqr",
               "fit_process_starima", "fit_process_fourcat")
  saved <- lapply(fitters, function(f) if (exists(f, envir = globalenv(), inherits = FALSE)) get(f, envir = globalenv()) else NULL)
  names(saved) <- fitters
  on.exit(for (f in fitters) {
    if (is.null(saved[[f]])) { if (exists(f, envir = globalenv(), inherits = FALSE)) rm(list = f, envir = globalenv()) }
    else assign(f, saved[[f]], envir = globalenv())
  }, add = TRUE)
  for (f in fitters) local({
    name <- f
    assign(name, function(...) { assign(name, list(...), envir = calls); data.frame() }, envir = globalenv())
  })

  train <- data.frame(date = as.Date("2024-01-06") + 7 * 0:9, target_group = "A", value = 1:10)
  fit <- function(model_id, params) fit_model_config(model_id, params, train_data = train, horizon = 3,
    quantiles_needed = c(0.5), seasonality = "E", data_type = "count", neighbor_graph = "graph", season_groups = "groups")

  fit("baseline_seasonal", list(follow_current_level = TRUE, recalibrate_uncertainty = TRUE))
  expect_true(calls$fit_process_baseline_seasonal$anchor)
  expect_true(calls$fit_process_baseline_seasonal$recalibrate)
  fit("baseline_opt", list())
  expect_equal(calls$fit_process_baseline_flat$window_size, 8)
  fit("inla", list(forecast_uncertainty = "tiny", use_offset = FALSE, interaction = "besagproper", seasonal = "season_group"))
  inla <- calls$fit_process_inla
  expect_identical(c(inla$forecast_uncertainty, inla$interaction, inla$seasonal), c("tiny", "besagproper", "season_group"))
  expect_false(inla$use_offset)
  expect_identical(c(inla$neighbor_graph, inla$season_groups), c("graph", "groups"))
  fit("calcopycat", list(recent_weeks_touse = 8L, resp_week_range = 4L, share_groups = FALSE, level_matching = TRUE))
  cc <- calls$fit_process_calcopycat
  expect_identical(list(cc$recent_weeks_touse, cc$resp_week_range, cc$share_groups, cc$level_matching, cc$seasonality),
                   list(8L, 4L, FALSE, TRUE, "E"))
  fit("newgbqr", list(fit_method = "full", model_type = "individual", num_bags = 20L, nrounds = 50L, num_leaves = 7L))
  gb <- calls$fit_process_flexgbqr
  expect_identical(list(gb$fit_method, gb$model_type, gb$num_bags, gb$nrounds, gb$num_leaves),
                   list("full", "individual", 20L, 50L, 7L))
  fit("starima", list(fourier_k = "auto"))
  expect_identical(calls$fit_process_starima$fourier_k, "auto")
  expect_identical(calls$fit_process_starima$origin_date, max(train$date) + 7L)
  fit_model_config("starima", list(), train, 3, 0.5, "E", origin_date = as.Date("2030-01-01"))
  expect_identical(calls$fit_process_starima$origin_date, as.Date("2030-01-01"))
  fit("fourcat", list())
  expect_identical(calls$fit_process_fourcat$zone, "E")
  expect_error(fit("nope", list()), "Unknown model")

  # The comparison engine fits through the same function.
  runner <- retrospective_model_runners(retrospective_default_settings())$calcopycat
  runner$run(train, 2, 0.5, "E", params = list(recent_weeks_touse = 5L))
  expect_identical(calls$fit_process_calcopycat$recent_weeks_touse, 5L)
  expect_identical(calls$fit_process_calcopycat$resp_week_range, 2L)
})

test_that("fit_model_config produces a forecast on real data", {
  skip_if_not_installed("simplets")
  suppressPackageStartupMessages(library(simplets))
  df <- read_raw_data(test_path("../../data/microhub-template.csv"))
  df <- df[df$date <= as.Date("2024-06-01"), ]
  out <- fit_model_config("baseline_regular", list(), df, horizon = 2, quantiles_needed = c(0.25, 0.5, 0.75), seasonality = "E")
  expect_gt(nrow(out), 0)
  expect_setequal(unique(out$target_group), unique(df$target_group))
})

test_that("configurations that made no difference are reported", {
  run_configs <- model_configs_as_run_configs(add_model_configs(default_model_configs(), dplyr::bind_rows(
    new_model_config("starima", list(fourier_k = "5")), new_model_config("starima", list(fourier_k = "2"))))$configs, "all")
  base <- tibble::tibble(reference_date = as.Date("2025-01-04"), horizon = 1:2, target_group = "A",
                         output_type = "quantile", output_type_id = "0.5", value = c(10, 12))
  forecasts <- dplyr::bind_rows(
    dplyr::mutate(base, model = "STArima"),
    dplyr::mutate(base[2:1, ], model = "STArima (K: 5)"),           # same rows, other order
    dplyr::mutate(base, model = "STArima (K: 2)", value = c(10, 13)),
    dplyr::mutate(base, model = "Regular Baseline"))
  expect_identical(identical_config_forecasts(forecasts, run_configs), list(c("STArima", "STArima (K: 5)")))
  expect_identical(identical_config_forecasts(forecasts[forecasts$model != "STArima (K: 5)", ], run_configs), list())
  expect_identical(identical_config_forecasts(NULL, run_configs), list())
})


test_that("failed configurations are reported in plain language", {
  failures <- tibble::tibble(
    reference_date = as.Date("2025-01-04") + 7 * 0:4, run_id = "x", model_id = "calcopycat",
    model = "Copycat (Trend weeks: 20)",
    message = "no historical analogs for group 'Delaware' have a full real matching window (raised in: calcopycat__fxn())")
  notes <- comparison_failure_notes(failures, scored_labels = c("Copycat"), n_dates = 5)
  expect_identical(notes, paste0("Copycat (Trend weeks: 20) failed for Delaware on 5 of 5 forecast weeks and is not scored: ",
                                 "there are not enough past seasons to match this many weeks of recent trend; try fewer weeks."))
  expect_match(comparison_failure_notes(failures[1, ], "Copycat (Trend weeks: 20)", 5), "on 1 of 5 forecast weeks and is only partly scored")
  expect_identical(plain_fit_error("boom (raised in: f() > g())"), "boom")
  expect_identical(comparison_failure_notes(failures[0, ], character(), 5), character())
})

test_that("variants are kept next to their model and counted for the combined forecast", {
  configs <- add_model_configs(default_model_configs(), new_model_config("inla", list(forecast_uncertainty = "tiny")))$configs
  expect_identical(configs$label[4:5], c("INFLAenza", "INFLAenza (Trend change: Steady)"))
  expect_identical(multi_variant_models(configs, "forecast"), c(INFLAenza = 2L))
  configs <- add_model_configs(configs, new_model_config("baseline_seasonal", list(follow_current_level = TRUE)))$configs
  expect_identical(names(multi_variant_models(configs, "compare")), "INFLAenza")
  configs$forecast[configs$label == "INFLAenza"] <- FALSE
  expect_length(multi_variant_models(configs, "forecast"), 0)
})

test_that("long generated names are shortened instead of failing", {
  long <- new_model_config("inla", list(forecast_uncertainty = "small", use_offset = FALSE,
                                        seasonal = "target_group", interaction = "iid_main"))
  expect_lte(nchar(long$label), MODEL_CONFIG_LABEL_MAX)
  expect_match(long$label, "^INFLAenza \\(")
  # adding it, and a second one whose shortened name collides, both work
  configs <- add_model_configs(default_model_configs(), long)$configs
  expect_true(long$id %in% configs$id)
  long2 <- new_model_config("inla", list(forecast_uncertainty = "small", use_offset = FALSE,
                                         seasonal = "target_group", interaction = "iid"))
  expect_no_error(configs <- add_model_configs(configs, long2)$configs)
  expect_true(all(nchar(configs$label) <= MODEL_CONFIG_LABEL_MAX))
  expect_false(anyDuplicated(tolower(configs$label)) > 0)
  long_label <- paste(rep("a", 100), collapse = "")
  expect_lte(nchar(model_config_unique_label(long_label, "starima", configs)), MODEL_CONFIG_LABEL_MAX)
  # a name typed by the user is still checked, not shortened
  expect_match(model_config_label_problem(paste("STArima", long_label), "starima", configs), "80 characters or fewer")
})

test_that("names generated by older versions are recognised", {
  expect_true(is_legacy_generated_label("flexGBQR (fit_method=fast; model_type=global; num_bags=20; nrounds=100; num_leaves=11)", "newgbqr"))
  expect_true(is_legacy_generated_label("Regular Baseline (default)", "baseline_regular"))
  expect_true(is_legacy_generated_label("STArima (fourier_k=3)", "starima"))
  expect_false(is_legacy_generated_label("STArima (K: 5)", "starima"))
  expect_false(is_legacy_generated_label("STArima K1 (custom name)", "starima"))
  expect_false(is_legacy_generated_label("Copycat", "calcopycat"))
  expect_false(is_legacy_generated_label("flexGBQR (fit_method=fast)", "starima"))
})

test_that("comparisons saved by older versions open without errors or duplicates", {
  # run_configs exactly as written by version 2.1: every run named after all
  # of its settings, ids with an index suffix.
  legacy <- tibble::tibble(
    run_id = c("baseline_regular__default__1", "newgbqr__fit_method_fast__num_bags_20__2",
               "inla__forecast_uncertainty_small__3", "starima__fourier_k_3__4", "starima__fourier_k_1__5"),
    model_id = c("baseline_regular", "newgbqr", "inla", "starima", "starima"),
    model_label = c("Regular Baseline", "flexGBQR", "INFLAenza", "STArima", "STArima"),
    run_label = c("Regular Baseline (default)",
                  "flexGBQR (fit_method=fast; model_type=global; num_bags=20; nrounds=100; num_leaves=11)",
                  "INFLAenza (forecast_uncertainty=small; use_offset=true; seasonal=shared; interaction=exchangeable)",
                  "STArima (fourier_k=3)", "STArima K1 (my name)"),
    params = list(list(), list(fit_method = "fast", model_type = "global", num_bags = 20L, nrounds = 100L, num_leaves = 11L),
                  list(forecast_uncertainty = "small", use_offset = TRUE, seasonal = "shared", interaction = "exchangeable"),
                  list(fourier_k = "3"), list(fourier_k = "1"))
  )
  merged <- NULL
  expect_no_error(merged <- merge_comparison_configs(default_model_configs(), legacy))
  # defaults are matched, not duplicated; new variants get today's short names; chosen names are kept
  expect_equal(sum(merged$model_id == "baseline_regular"), 1)
  expect_equal(sum(merged$model_id == "starima" & merged$label == "STArima"), 1)
  expect_true(all(c("flexGBQR (Bags: 20)", "STArima K1 (my name)") %in% merged$label))
  expect_true(any(grepl("^INFLAenza \\(", merged$label)))
  expect_true(all(nchar(merged$label) <= MODEL_CONFIG_LABEL_MAX))
  expect_setequal(merged$id[merged$compare], vapply(seq_len(nrow(legacy)), function(i)
    model_config_key(legacy$model_id[[i]], legacy$params[[i]]), character(1)))
})

test_that("the combined forecast defaults to one configuration per model", {
  configs <- default_model_configs()
  configs <- add_model_configs(configs, new_model_config("starima", list(fourier_k = "1")))$configs
  configs <- add_model_configs(configs, new_model_config("fourcat"))$configs
  done <- c("Regular Baseline", "INFLAenza", "Copycat", "STArima (K: 1)", "STArima", "flexGBQR", "FourCAT")
  members <- default_ensemble_members(done, configs)
  expect_setequal(members, c("INFLAenza", "Copycat", "flexGBQR", "STArima"))
  # the first STArima in the table is kept, whichever finished first
  expect_false("STArima (K: 1)" %in% members)
  # with the recommended STArima removed, its variant takes its place
  expect_true("STArima (K: 1)" %in% default_ensemble_members(setdiff(done, "STArima"), configs))
  # only variants of one model: all of them, so a combined forecast is possible
  expect_setequal(default_ensemble_members(c("Regular Baseline", "STArima", "STArima (K: 1)"), configs),
                  c("STArima", "STArima (K: 1)"))
})

test_that("INFLAenza's spatial structure is offered only from Research, unless already in use", {
  spec <- model_catalog()$inla$params$interaction
  expect_false("besagproper" %in% editor_param_spec("interaction", spec, "exchangeable")$choices)
  expect_true("besagproper" %in% editor_param_spec("interaction", spec, "exchangeable", research = TRUE)$choices)
  expect_true("besagproper" %in% editor_param_spec("interaction", spec, "besagproper")$choices)
  other <- model_catalog()$inla$params$seasonal
  expect_identical(editor_param_spec("seasonal", other, "shared"), other)
})
