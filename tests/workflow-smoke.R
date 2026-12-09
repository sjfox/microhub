source("app.R")
library(testthat)
testServer(server, {
  session$setInputs(forecast_date = as.Date("2024-09-25"), data_to_drop = "0 weeks", forecast_output = "all",
    country_select = "Paraguay", seasonality = "E", forecast_horizon = 4, data_type = "count",
    retrospective_data_type = "count", retrospective_seasonality = "E", retrospective_horizon = 4)
  process_uploaded_data(list(name = "Paraguay-example.csv", datapath = file.path(getwd(), "data/microhub-template.csv")))
  # A file that fails is not loaded: its problems are listed and the data in
  # use stay (server/data_setup.R, shared with Test model performance).
  loaded_rows <- nrow(rv$raw_data)
  bad_csv <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(date = "2025-01-04", group = "A", amount = 1), bad_csv, row.names = FALSE)
  process_uploaded_data(list(name = "bad.csv", datapath = bad_csv))
  expect_equal(nrow(rv$raw_data), loaded_rows)
  expect_true(rv$valid_data)
  expect_match(rv$upload_errors, "Missing columns", all = FALSE)
  session$flushReact()
  expect_match(output$active_dataset_ui$html, "This file was not loaded", fixed = TRUE)
  expect_match(output$active_dataset_ui$html, "Paraguay-example.csv", fixed = TRUE)
  # Choosing a data type the data do not fit blocks runs until it changes back.
  session$setInputs(data_type = "proportion")
  expect_false(rv$valid_data)
  expect_match(rv$upload_errors, "outside the 0-1 range")
  session$setInputs(data_type = "count")
  expect_true(rv$valid_data)
  expect_null(rv$upload_errors)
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
  reg_id <- new_model_config("baseline_regular")$id
  run_baseline_regular_model(show_progress = FALSE)
  expect_true(forecasts_current())
  expect_gt(nrow(rv$model_results[[reg_id]]), 0)
  original <- rv$model_results[[reg_id]]
  session$setInputs(forecast_horizon = 3)
  expect_false(forecasts_current())
  expect_identical(original, rv$model_results[[reg_id]])
  expect_error(combined_results(), class = "shiny.silent.error")
  run_baseline_regular_model(show_progress = FALSE)
  expect_true(forecasts_current())
  expect_equal(max(rv$model_results[[reg_id]]$horizon), 2)
  # The Results plot download must produce a PNG for the model on screen.
  session$setInputs(forecast_result_model = "Regular Baseline")
  png_path <- output$ensemble_plot_download
  expect_true(file.exists(png_path))
  expect_identical(readBin(png_path, "raw", 4), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  # Three target groups: all of them together by default, or one at a time.
  expect_equal(forecast_result_groups(), c("Adult", "Overall", "Pediatric"))
  expect_match(output$forecast_result_group_ui$html, "All groups")
  session$setInputs(forecast_result_group = "Pediatric")
  expect_equal(forecast_result_groups(), "Pediatric")
  expect_match(basename(output$ensemble_plot_download), "regular_baseline_pediatric")
  session$setInputs(forecast_result_group = ALL_GROUPS_CHOICE)
  # Export > Model settings used: the settings behind the forecasts, loadable again.
  used <- model_configs_from_json(readLines(output$download_model_settings_used))
  expect_equal(used$id, reg_id)
  expect_true(used$forecast)
  expect_true(file.info(output$download_plots_pdf)$size > 0)
  # Export > Save this week's forecast: data, forecasts, settings and a note.
  week_zip <- output$download_weekly_archive
  week_files <- zip::zip_list(week_zip)$filename
  expect_true(any(startsWith(week_files, "data_")) && any(startsWith(week_files, "forecasts_")))
  expect_true("about-this-forecast.txt" %in% week_files)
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
  # Regression: ticking zero configurations must not fall back to running everything.
  model_configs(dplyr::mutate(default_model_configs(), forecast = FALSE))
  expect_null(run_default_model_suite())
  expect_true(is.null(rv$run_all_results))
  # Generate forecast runs exactly the ticked configurations, with their settings.
  suite_env <- environment(run_default_model_suite)
  real_run_model_config <- get("run_model_config", envir = suite_env)
  captured <- list()
  assign("run_model_config", function(config, show_progress = TRUE) captured[[length(captured) + 1]] <<- config, envir = suite_env)
  steady <- new_model_config("inla", list(forecast_uncertainty = "small", interaction = "iid_main", seasonal = "target_group"))
  model_configs(dplyr::bind_rows(dplyr::mutate(default_model_configs(), forecast = FALSE), steady))
  run_default_model_suite()
  expect_length(captured, 1)
  expect_identical(captured[[1]]$params[[1]][c("forecast_uncertainty", "interaction", "seasonal")],
                   list(forecast_uncertainty = "small", interaction = "iid_main", seasonal = "target_group"))
  # Long generated names are shortened to the 80-character limit.
  expect_identical(captured[[1]]$label, shorten_config_label("INFLAenza (Trend change: Moderate \u00b7 Seasonality: One curve per target group \u00b7 Groups: Independent + main trend)"))
  expect_match(captured[[1]]$label, "^INFLAenza \\(Trend change: Moderate .*\\.\\.\\.$")
  expect_equal(rv$run_all_results$status, c("Complete", "Not available"))
  assign("run_model_config", real_run_model_config, envir = suite_env)

  # Two variants of one model run side by side under their own names. With
  # no other model ticked, both join the combined forecast (one per model
  # would leave a single member).
  session$setInputs(forecast_horizon = 2)
  variants <- dplyr::mutate(default_model_configs(), forecast = model_id %in% c("baseline_regular", "starima"))
  variants <- add_model_configs(variants, new_model_config("starima", list(fourier_k = "1")))$configs
  model_configs(variants)
  run_default_model_suite()
  expect_true(all(rv$run_all_results$status == "Complete"))
  expect_setequal(as.character(unique(combined_results()$model)), c("Regular Baseline", "STArima", "STArima (K: 1)", "Ensemble"))
  expect_setequal(rv$ensemble_members, c("STArima", "STArima (K: 1)"))
  expect_true(forecasts_current())
  expect_setequal(vapply(available_model_plot_results(), `[[`, "", "name"), c("Regular Baseline", "STArima", "STArima (K: 1)", "Ensemble"))
  # Unticking or adding a configuration leaves current forecasts valid;
  # editing one that produced a forecast makes them out of date.
  k1 <- variants$id[variants$label == "STArima (K: 1)"]
  model_configs(set_model_config_flag(model_configs(), k1, "forecast", FALSE))
  expect_true(forecasts_current())
  session$flushReact()
  expect_match(output$forecast_freshness_ui$html, "Model selection changed")
  expect_match(output$forecast_freshness_ui$html, "unticked STArima (K: 1)", fixed = TRUE)
  # The weighting note: two STArima configurations were ticked when it ran.
  model_configs(set_model_config_flag(model_configs(), k1, "forecast", TRUE))
  session$flushReact()
  expect_null(output$forecast_freshness_ui)
  expect_match(output$forecast_model_configs_ui$html, "STArima has 2 configurations ticked")
  model_configs(set_model_config_flag(model_configs(), k1, "forecast", FALSE))
  model_configs(add_model_configs(model_configs(), new_model_config("starima", list(fourier_k = "6"), forecast = FALSE))$configs)
  expect_true(forecasts_current())
  # Editing one that produced a forecast drops only that forecast (and the
  # combined forecast it was in); the others stay current.
  model_configs(update_model_config(model_configs(), k1, list(fourier_k = "2")))
  session$flushReact()
  expect_true(forecasts_current())
  expect_false(k1 %in% names(rv$model_results))
  expect_true(has_forecast_rows(rv$model_results[[variants$id[variants$label == "STArima"]]]))
  expect_null(rv$ensemble_members)
  expect_null(rv$ensemble)
  # Renaming keeps the forecast under the new name.
  st <- variants$id[variants$label == "STArima"]
  model_configs(update_model_config(model_configs(), st, model_configs()$params[[which(model_configs()$id == st)]], label = "STArima main"))
  session$flushReact()
  expect_true(forecasts_current())
  expect_identical(unique(as.character(rv$model_results[[st]]$model)), "STArima main")
  # Removing it drops its forecast; Regular Baseline's stays.
  model_configs(remove_model_config(model_configs(), st))
  session$flushReact()
  expect_true(forecasts_current())
  expect_identical(names(rv$model_results), variants$id[variants$label == "Regular Baseline"])

  # The editor: test several values from the Compare tab.
  model_configs(default_model_configs())
  session$setInputs(model_config_event = list(type = "add", context = "compare", id = "", nonce = 1))
  session$setInputs(mc_model = "starima", mc_multi = TRUE)
  session$setInputs(mc_p_fourier_k = c("2", "5"), mc_label = "")
  session$flushReact()
  expect_match(output$mc_preview_ui$html, "Adds 2 configurations")
  session$setInputs(mc_save = 1)
  added <- model_configs()[model_configs()$model_id == "starima", ]
  expect_identical(added$label, c("STArima", "STArima (K: 2)", "STArima (K: 5)"))
  expect_identical(added$forecast, c(TRUE, FALSE, FALSE))
  expect_true(all(added$compare))
  # Editing through the editor: the generated name follows the settings, and
  # "Test several values" left on from adding does not apply to an edit.
  session$setInputs(model_config_event = list(type = "edit", context = "forecast", id = added$id[[3]], nonce = 2))
  session$flushReact()
  expect_no_match(output$mc_params_ui$html, "separate values with commas")
  session$setInputs(mc_p_fourier_k = "4", mc_label = "STArima (K: 5)")
  session$setInputs(mc_save = 2)
  expect_identical(model_configs()$label[model_configs()$model_id == "starima"], c("STArima", "STArima (K: 2)", "STArima (K: 4)"))
  # A name that breaks the rules is refused and nothing changes.
  before <- model_configs()
  session$setInputs(model_config_event = list(type = "add", context = "forecast", id = "", nonce = 3))
  session$setInputs(mc_model = "calcopycat", mc_multi = FALSE)
  session$setInputs(mc_p_recent_weeks_touse = 8, mc_p_resp_week_range = 2, mc_p_share_groups = TRUE,
                    mc_p_level_matching = FALSE, mc_label = "Ensemble")
  session$setInputs(mc_save = 3)
  expect_identical(model_configs(), before)
  session$setInputs(mc_label = "Copycat short")
  session$setInputs(mc_save = 4)
  short <- model_configs()[model_configs()$label == "Copycat short", ]
  expect_identical(short$params[[1]]$recent_weeks_touse, 8L)
  expect_true(short$forecast && short$compare)
  # Row events: tick, and Regular Baseline cannot be removed.
  session$setInputs(model_config_event = list(type = "toggle", context = "compare", id = short$id, value = FALSE, nonce = 4))
  expect_false(model_configs()$compare[model_configs()$id == short$id])
  session$setInputs(model_config_event = list(type = "remove", context = "forecast", id = reg_id, nonce = 5))
  expect_true(reg_id %in% model_configs()$id)
  session$setInputs(model_config_event = list(type = "remove", context = "forecast", id = short$id, nonce = 6))
  expect_false(short$id %in% model_configs()$id)

  # Compare uses the same configurations; Regular Baseline is always the
  # reference; experimental models are offered too, marked experimental.
  model_configs(set_model_config_flag(model_configs(), reg_id, "compare", FALSE))
  model_configs(dplyr::bind_rows(model_configs(), new_model_config("fourcat", forecast = FALSE, compare = TRUE)))
  rc <- comparison_run_configs()
  expect_identical(rc$run_label[[1]], "Regular Baseline")
  expect_true(all(c("STArima (K: 2)", "STArima (K: 4)") %in% rc$run_label))
  expect_true("FourCAT" %in% rc$run_label)
  session$flushReact()
  expect_match(output$compare_model_configs_ui$html, "reference")
  expect_match(output$compare_model_configs_ui$html, "experimental")
  expect_match(output$forecast_model_configs_ui$html, "STArima \\(K: 4\\)")

  # Comparison results hand the best configuration back to the forecast.
  configs <- default_model_configs()
  configs <- add_model_configs(configs, new_model_config("starima", list(fourier_k = "1"), forecast = FALSE))$configs
  configs$compare <- configs$model_id %in% c("baseline_regular", "starima")
  model_configs(configs)
  session$flushReact()
  comparison <- run_retrospective_forecasts(rv$raw_data, reference_dates = sort(unique(rv$raw_data$date))[c(130, 134)],
    run_configs = comparison_run_configs(), horizon = 2L, seasonality = "E", quantiles_needed = rv$quantiles_needed,
    output_dir = tempfile("best-comparison-"), auto_ensemble = TRUE, reference_model = "Regular Baseline")
  expect_setequal(unique(as.character(comparison$forecasts$model)), c("Regular Baseline", "STArima", "STArima (K: 1)", "Ensemble"))
  adopt_comparison_result(comparison, current_comparison_settings())
  session$flushReact()
  expect_false(comparison_result_stale())
  # A Forecast tick does not touch the comparison; a Compare tick does.
  reg_cfg <- model_configs()$id[model_configs()$model_id == "baseline_seasonal"]
  model_configs(set_model_config_flag(model_configs(), reg_cfg, "forecast", FALSE))
  session$flushReact()
  expect_false(comparison_result_stale())
  model_configs(set_model_config_flag(model_configs(), reg_cfg, "compare", TRUE))
  session$flushReact()
  expect_true(comparison_selection_changed())
  expect_false(comparison_settings_changed())
  # The out-of-date notice sits above the steps, as on Real-time forecast.
  expect_match(output$comparison_freshness_ui$html, "Model selection changed", fixed = TRUE)
  model_configs(set_model_config_flag(model_configs(), reg_cfg, "compare", FALSE))
  model_configs(set_model_config_flag(model_configs(), reg_cfg, "forecast", TRUE))
  best <- comparison_best_configs()
  expect_identical(best$model_id, "starima")
  session$flushReact()
  expect_match(output$comparison_use_best_ui$html, best$run_label, fixed = TRUE)
  # Download best versions: one version per model, the best STArima among
  # them, ticked for Generate forecast and loadable with Load settings.
  best_settings <- model_configs_from_json(readLines(output$download_best_model_settings))
  expect_true(best$run_label %in% best_settings$label)
  expect_equal(anyDuplicated(best_settings$model_id), 0L)
  expect_true(all(best_settings$forecast))
  # 3. Export > Model settings used: every configuration compared.
  used_settings <- model_configs_from_json(readLines(output$download_comparison_model_settings))
  expect_setequal(used_settings$label, comparison$run_configs$run_label)
  expect_true(all(used_settings$compare))
  # Extending that comparison refits nothing it already scored.
  expect_identical(align_run_ids_with_result(comparison_run_configs(), comparison$run_configs)$run_id,
                   comparison$run_configs$run_id)
  # Use these versions in Real-time forecast: the best STArima is ticked and
  # first among STArima's versions, the others unticked.
  session$setInputs(use_best_model_configs = 1)
  session$setInputs(confirm_use_best_model_configs = 1)
  starima_rows <- model_configs()[model_configs()$model_id == "starima", ]
  expect_equal(starima_rows$label[[1]], best$run_label)
  expect_equal(starima_rows$forecast, c(TRUE, rep(FALSE, nrow(starima_rows) - 1)))
  retrospective$result <- NULL

  # Settings file: save, then load it back through the confirmation.
  saved_configs <- model_configs()
  settings_path <- output$download_model_settings
  expect_identical(model_configs_from_json(paste(readLines(settings_path), collapse = "\n"))$id, saved_configs$id)
  model_configs(default_model_configs())
  session$setInputs(upload_model_settings = list(datapath = settings_path, name = "settings.json"))
  session$setInputs(confirm_replace_model_configs = 1)
  expect_identical(model_configs()$id, saved_configs$id)
  expect_identical(model_configs()$forecast, saved_configs$forecast)
  session$setInputs(reset_model_configs = 1)
  session$setInputs(confirm_replace_model_configs = 2)
  expect_identical(model_configs(), default_model_configs())

  # Explore models: Run fits exactly the form's settings, one variant at a
  # time; new settings join the model list unticked; Forecast shown lists the
  # model's variants with a forecast, and the plot follows it. A variant that
  # is not a member leaves the combined forecast alone.
  model_configs(default_model_configs())
  run_default_model_suite()
  expect_true(has_forecast_rows(rv$ensemble))
  ensemble_before <- rv$ensemble
  default_st <- new_model_config("starima")$id
  session$flushReact()
  expect_identical(unname(explore_shown_choices("starima")), default_st)
  expect_match(output$explore_form_ui_starima$html, "Variant name (optional)", fixed = TRUE)
  expect_match(output$explore_form_ui_starima$html, "Reset to default", fixed = TRUE)
  expect_no_match(output$explore_form_ui_starima$html, "Also use in", fixed = TRUE)
  expect_no_match(output$explore_form_ui_newgbqr$html, "More settings", fixed = TRUE)
  expect_match(output$explore_form_ui_newgbqr$html, "explore_newgbqr_p_num_leaves", fixed = TRUE)
  session$setInputs(explore_starima_p_fourier_k = "1", explore_starima_name = "")
  n_configs <- nrow(model_configs())
  run_explore_variant("starima")
  k1 <- new_model_config("starima", list(fourier_k = "1"))$id
  k1_row <- model_configs()[model_configs()$id == k1, ]
  expect_identical(k1_row$label, "STArima (K: 1)")
  expect_false(k1_row$forecast)
  expect_false(k1_row$compare)
  expect_equal(nrow(model_configs()), n_configs + 1)
  expect_gt(nrow(rv$model_results[[k1]]), 0)
  expect_true(forecasts_current())
  expect_identical(rv$ensemble, ensemble_before)
  expect_true("STArima (K: 1)" %in% combined_results()$model)
  session$flushReact()
  expect_identical(explore_shown_config("starima")$id, k1)
  expect_match(output$explore_shown_ui_starima$html, "Forecast shown", fixed = TRUE)
  expect_match(output$explore_shown_detail_starima$html, "Not used in Generate forecast")
  png_path <- output$starima_plot_download
  expect_match(basename(png_path), "starima_k_1")
  expect_identical(readBin(png_path, "raw", 4), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  # The plot follows Forecast shown.
  session$setInputs(explore_starima_shown = default_st)
  expect_identical(explore_shown_config("starima")$id, default_st)
  expect_match(basename(output$starima_plot_download), "plot-starima_")
  # The same settings under a new name rerun the existing configuration.
  session$setInputs(explore_starima_name = "My K1")
  run_explore_variant("starima")
  expect_equal(nrow(model_configs()), n_configs + 1)
  expect_identical(model_configs()$label[model_configs()$id == k1], "STArima (K: 1)")
  expect_identical(explore_shown_config("starima")$id, k1)
  # A name already used by another configuration is refused.
  session$setInputs(explore_starima_p_fourier_k = "2", explore_starima_name = "STArima (K: 1)")
  run_explore_variant("starima")
  expect_equal(nrow(model_configs()), n_configs + 1)
  # Another new variant also joins the list unticked.
  session$setInputs(explore_starima_name = "")
  run_explore_variant("starima")
  k2 <- new_model_config("starima", list(fourier_k = "2"))$id
  expect_false(model_configs()$forecast[model_configs()$id == k2])
  expect_false(model_configs()$compare[model_configs()$id == k2])
  expect_identical(rv$ensemble, ensemble_before)
  # Copy the recommended variant's settings to the form; rerunning it (a
  # member) clears the combined forecast.
  session$setInputs(explore_starima_shown = default_st)
  session$setInputs(explore_starima_copy = 1)
  expect_identical(explore_form_base$starima, new_model_config("starima")$params[[1]])
  session$setInputs(explore_starima_p_fourier_k = "3")
  run_explore_variant("starima")
  expect_null(rv$ensemble)
  expect_identical(explore_shown_config("starima")$id, default_st)
  # Models without settings (FourCAT) get their only configuration on first use.
  expect_identical(explore_add_variant("fourcat", list())$config$model_id, "fourcat")
  expect_true("fourcat" %in% model_configs()$model_id)
  model_configs(default_model_configs())
  session$setInputs(forecast_horizon = 4)

  # A reopened stopped project retains its partial status and requested dates.
  result <- run_retrospective_forecasts(rv$raw_data, reference_dates = sort(unique(rv$raw_data$date))[140:141],
    models = "baseline_regular", horizon = 1L, seasonality = "E", quantiles_needed = rv$quantiles_needed,
    output_dir = tempfile("reopen-comparison-"), auto_ensemble = FALSE)
  readr::write_csv(data.frame(reference_date = sort(unique(rv$raw_data$date))[140:142], status = "stopped"),
    file.path(result$output_dir, "comparison_completion.csv"))
  process_retrospective_load(result$output_dir)
  # Opening it ticks exactly its configurations for Compare; Forecast ticks stay.
  expect_identical(model_configs()$label[model_configs()$compare], "Regular Baseline")
  expect_true(all(model_configs()$forecast))
  expect_true(comparison_job$cancelled)
  # A stopped comparison is never extended: the next run starts fresh.
  expect_true(retrospective$result_incomplete)
  expect_true(comparison_settings_changed())
  expect_match(comparison_job$message, "incomplete")
  expect_gt(nrow(retrospective$result$forecasts), 0)

  # Saved comparisons record their safeguards and reopen with them: Compare's
  # own settings are set to the saved ones, so it can be extended.
  session$setInputs(retrospective_limit_growth = TRUE, retrospective_excluded_seasons = character(0))
  same <- run_retrospective_forecasts(rv$raw_data, reference_dates = sort(unique(rv$raw_data$date))[140],
    models = "baseline_regular", horizon = 1L, seasonality = "E", quantiles_needed = rv$quantiles_needed,
    output_dir = tempfile("safeguard-comparison-"), auto_ensemble = FALSE)
  write_retrospective_safeguards(same$output_dir, list(growth_cap = TRUE, excluded_seasons = integer(),
                                                       data_to_drop = 2L, country = "Paraguay"))
  process_retrospective_load(same$output_dir)
  expect_true(retrospective$result$safeguards$growth_cap)
  # Every run setting comes back and is listed in the run summary.
  expect_identical(retrospective$result$safeguards$data_to_drop, 2L)
  expect_identical(retrospective$result$safeguards$country, "Paraguay")
  session$flushReact()
  summary_html <- output$retrospective_run_summary_ui$html
  for (shown in c("Paraguay", "Recent incomplete weeks excluded", "Weeks ahead", "Data type"))
    expect_match(summary_html, shown, fixed = TRUE)
  expect_false(retrospective$result_incomplete)
  # Once the browser applies the restored settings (update*Input() does not
  # change inputs here, so set them as the browser would), the comparison is
  # current; changing one makes it out of date, so the next run starts fresh.
  snap <- retrospective$result_settings
  expect_identical(snap$country, "Paraguay")
  session$setInputs(retrospective_start_week = snap$start, retrospective_end_week = snap$end,
    retrospective_horizon = snap$horizon, retrospective_seasonality = snap$seasonality,
    retrospective_data_type = snap$data_type, retrospective_data_to_drop = weeks_to_drop_choice(snap$data_to_drop),
    retrospective_country_select = snap$country, retrospective_limit_growth = snap$growth_cap,
    retrospective_excluded_seasons = as.character(snap$excluded_seasons))
  expect_false(comparison_settings_changed())
  session$setInputs(retrospective_horizon = snap$horizon + 1L)
  expect_true(comparison_settings_changed())
  session$flushReact()
  expect_match(output$comparison_freshness_ui$html, "Settings changed", fixed = TRUE)
  write_retrospective_safeguards(same$output_dir, list(growth_cap = TRUE, excluded_seasons = 2022L))
  process_retrospective_load(same$output_dir)
  expect_equal(retrospective$result$safeguards$excluded_seasons, 2022L)
  expect_identical(isolate(retrospective$pending_excluded_seasons), "2022")
  expect_false(retrospective$result_incomplete)
  session$setInputs(retrospective_excluded_seasons = "2022")
  expect_match(output$comparison_safeguards_ui$html, "seasons left out of training: 2022")
  # The Real-time forecast's settings do not change the comparison's...
  session$setInputs(limit_growth = FALSE, excluded_seasons = "2023")
  expect_true(comparison_safeguards()$growth_cap)
  expect_equal(comparison_safeguards()$excluded_seasons, 2022L)
  # ...until they are copied with Use the real-time forecast's data and settings.
  use_weekly_comparison_data()
  expect_identical(isolate(retrospective$pending_excluded_seasons), "2023")
  session$setInputs(limit_growth = TRUE, excluded_seasons = character(0))
  # Test model performance's own example: finalized data covering the whole
  # 2025-26 season, with its forecast weeks inside the data.
  use_comparison_example()
  expect_true(retrospective$valid_data)
  expect_identical(retrospective$upload_name, COMPARISON_EXAMPLE_NAME)
  expect_setequal(unique(as.character(retrospective$raw_data$target_group)),
                  c("Delaware", "Florida", "Georgia", "Maryland", "North Carolina"))
  example_dates <- sort(unique(as.Date(retrospective$raw_data$date)))
  expect_true(all(as.Date(COMPARISON_EXAMPLE_WEEKS) %in% example_dates))
  expect_gte(sum(example_dates > as.Date(COMPARISON_EXAMPLE_WEEKS[[2]])), 6)
  session$flushReact()
  expect_match(output$retrospective_upload_status_ui$html, "Example data")
  # INFLAenza files (server/inla_files.R): checked against this page's own
  # groups, kept apart from Real-time forecast's, and cleared by new data.
  graph_csv <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(target_group = c("Delaware", "Maryland"), neighbor = c("Maryland", "North Carolina")),
                   graph_csv, row.names = FALSE)
  rt_graph <- rv$neighbor_graph
  session$setInputs(retrospective_neighbor_graph_file = data.frame(name = "graph.csv", size = file.size(graph_csv),
    type = "text/csv", datapath = graph_csv, stringsAsFactors = FALSE))
  expect_equal(nrow(retrospective$neighbor_graph), 2)
  expect_identical(retrospective$neighbor_graph_name, "graph.csv")
  expect_identical(rv$neighbor_graph, rt_graph)
  session$flushReact()
  expect_match(output$retrospective_neighbor_graph_status_ui$html, "Neighbor graph loaded (graph.csv): 2 neighbor pair(s)", fixed = TRUE)
  use_comparison_example()
  expect_null(retrospective$neighbor_graph)
  # A saved comparison unzipped into a folder opens from Choose folder: the
  # browser sends each file with its path inside the chosen folder.
  folder_files <- list.files(same$output_dir, recursive = TRUE)
  uploaded <- data.frame(name = basename(folder_files), size = file.size(file.path(same$output_dir, folder_files)),
                         type = "text/csv", datapath = file.path(same$output_dir, folder_files), stringsAsFactors = FALSE)
  retrospective$result <- NULL
  session$setInputs(retrospective_folder_paths = file.path("my-comparison", folder_files))
  session$setInputs(retrospective_folder = uploaded)
  session$flushReact()
  expect_null(retrospective$upload_errors)
  expect_false(is.null(retrospective$result))
  expect_true(file.exists(retrospective$result$zip_path))
  # A comparison saved before 2.1.0 (no format number) is refused, with a reason.
  settings_path <- file.path(same$output_dir, "retrospective_run_settings.csv")
  old <- readr::read_csv(settings_path, show_col_types = FALSE, col_types = readr::cols(.default = "c"))
  readr::write_csv(old[old$field != "comparison_format", ], settings_path)
  process_retrospective_load(same$output_dir)
  expect_match(retrospective$upload_errors, "older version of MicroHub")

  # Leaving out a season: the picker lists past seasons, models train on the
  # joined series, and forecasts land on the same real weeks.
  model_configs(default_model_configs())
  session$setInputs(excluded_seasons = character(0), forecast_horizon = 4, data_type = "count")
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

  # Several datasets in one file (a dataset column): each is forecast on its
  # own, with its own country and data type, on both pages.
  reset_forecast_state(rv, session)
  process_uploaded_data(list(name = "datasets.csv", datapath = file.path(getwd(), "data/microhub-template-datasets.csv")))
  session$flushReact()
  expect_true(rv$valid_data)
  datasets <- c("CountryA", "CountryB", "CountryC", "CountryD")
  expect_identical(forecast_datasets$values(), datasets)
  expect_match(output$dataset_settings_ui$html, "dataset_country_4", fixed = TRUE)
  session$setInputs(dataset_country_1 = "Chile", dataset_country_2 = "United States of America",
                    dataset_data_type_1 = "count", dataset_data_type_2 = "count")
  expect_identical(forecast_datasets$zones()$CountryA, zone_of_country("Chile"))
  expect_false(identical(forecast_datasets$zones()$CountryA, forecast_datasets$zones()$CountryB))
  session$setInputs(forecast_date = max(rv$raw_data$date) + 4L, forecast_horizon = 2, excluded_seasons = character(0))
  expect_identical(dataset_values(fcast_data()), datasets)
  model_configs(variants)
  run_default_model_suite()
  expect_true(all(rv$run_all_results$status == "Complete"))
  res <- combined_results()
  expect_identical(dataset_values(res), datasets)
  ens <- res[res$model == "Ensemble", ]
  expect_identical(dataset_values(ens), datasets)
  expect_equal(nrow(ens), nrow(res[res$model == "STArima", ]))
  # Each dataset is fit on its own rows only: the Regular Baseline starts from
  # each dataset's own latest value (the datasets differ in scale).
  baseline_rows <- rv$model_results[[variants$id[variants$model_id == "baseline_regular"]]]
  for (d in datasets) {
    last_obs <- dataset_slice(fcast_data(), d) |> dplyr::filter(target_group == "Overall") |>
      dplyr::slice_max(date, n = 1) |> dplyr::pull(value)
    first_median <- dataset_slice(baseline_rows, d) |>
      dplyr::filter(target_group == "Overall", output_type_id == "0.5", horizon >= 0) |>
      dplyr::slice_min(horizon, n = 1) |> dplyr::pull(value)
    expect_gt(first_median / last_obs, 0.7)
    expect_lt(first_median / last_obs, 1.4)
  }
  # Results show one dataset at a time.
  session$setInputs(forecast_result_model = "Ensemble", forecast_result_dataset = "CountryB")
  expect_identical(forecast_result_dataset(), "CountryB")
  session$flushReact()
  expect_match(output$forecast_result_dataset_ui$html, "CountryD", fixed = TRUE)
  expect_s3_class(forecast_result_plot_obj(), "ggplot")
  # Hub files: a folder per dataset.
  hub_zip <- tempfile(fileext = ".zip")
  write_hub_submission_zip(res, hub_zip, "Team", "wk inc")
  expect_setequal(unique(sub("/.*$", "", zip::zip_list(hub_zip)$filename)), datasets)
  # An outside model needs the dataset column, and keeps it.
  outside <- dplyr::filter(res, model == "STArima") |> dplyr::mutate(model = "Partner")
  outside_csv <- tempfile(fileext = ".csv")
  readr::write_csv(outside, outside_csv)
  checked <- validate_outside_model(outside_csv, dplyr::filter(res, model != "Ensemble"), forecast_data_types())
  expect_length(checked$errors, 0)
  expect_identical(dataset_values(checked$data), datasets)
  readr::write_csv(dplyr::select(outside, -dataset), outside_csv)
  expect_match(validate_outside_model(outside_csv, res, "count")$errors$cols, "dataset")
  # One report per dataset, in one PDF, without falling back to the error page.
  reports <- lapply(forecast_runs(), function(run) build_forecast_report(run$country, run$data,
    dataset_slice(rv$ensemble, run$name), input$forecast_date, "0 weeks", run$zone))
  report_pdf <- tempfile(fileext = ".pdf")
  write_forecast_report_pdf(reports, report_pdf)
  expect_gt(file.size(report_pdf), 0)
  # Test model performance takes the data with each dataset's settings.
  use_weekly_comparison_data()
  session$flushReact()
  expect_identical(comparison_datasets$values(), datasets)
  expect_match(output$retrospective_dataset_settings_ui$html, "<option value=\"Chile\" selected>Chile</option>", fixed = TRUE)

  # A file with a single named dataset keeps the column in its forecasts, but
  # Results shows no Dataset picker (as the data panel shows none).
  one_csv <- tempfile(fileext = ".csv")
  readr::write_csv(dplyr::filter(read_raw_data("data/microhub-template-datasets.csv"), dataset == "CountryA"), one_csv)
  reset_forecast_state(rv, session)
  process_uploaded_data(list(name = "one-dataset.csv", datapath = one_csv))
  session$flushReact()
  run_default_model_suite()
  expect_true(all(rv$run_all_results$status == "Complete"))
  expect_identical(dataset_values(combined_results()), "CountryA")
  expect_identical(forecast_result_dataset(), "CountryA")
  session$flushReact()
  expect_null(output$forecast_result_dataset_ui)
})
cat("WORKFLOW SMOKE PASSED\n")
