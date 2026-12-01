# Shared model runners ========================================================

input_or_default <- function(value, default) {
  if (is.null(value) || length(value) == 0) {
    return(default)
  }

  value
}

default_model_settings <- function(has_population = FALSE) {
  list(
    inla = list(
      forecast_uncertainty = "default",
      use_offset = isTRUE(has_population),
      interaction = "exchangeable",
      seasonal = "shared"
    ),
    copycat = list(
      recent_weeks_touse = 100,
      resp_week_range = 2,
      share_groups = TRUE
    ),
    calcopycat = list(
      recent_weeks_touse = 12,
      resp_week_range = 2,
      share_groups = TRUE,
      level_matching = FALSE
    ),
    newgbqr = list(
      model_type = "global",
      num_bags = 50L,
      fit_method = "fast"
    ),
    fourcat = list(
      seeds = c(41L, 42L, 43L)
    )
  )
}

with_optional_model_progress <- function(message, show_progress, code) {
  if (isTRUE(show_progress)) {
    withProgress(message = message, value = 0, code)
  } else {
    force(code)
  }
}

model_progress <- function(amount, detail, show_progress) {
  if (isTRUE(show_progress)) {
    incProgress(amount, detail = detail)
  }
}

build_model_plot <- function(forecast_df, caption) {
  grid <- plot_forecasts(
    forecast_df = forecast_df,
    data_df = plot_data(),
    seasonality = input$seasonality
  )

  ggdraw(add_sub(
    grid,
    caption,
    x = 1,
    hjust = 1,
    size = 11,
    color = "gray20"
  ))
}

save_model_plot_png <- function(plot_path, plot_obj) {
  dir.create(dirname(plot_path), recursive = TRUE, showWarnings = FALSE)
  ggsave(
    filename = plot_path,
    plot = plot_obj,
    device = "png",
    width = 8,
    height = 8,
    dpi = 300,
    bg = "white"
  )
}

clear_model_run_output <- function(rv_key, plot_output_id, download_button_id) {
  rv[[rv_key]] <- NULL
  output[[plot_output_id]] <- renderPlot(NULL)
  disable(download_button_id)
}

clear_default_model_suite_outputs <- function() {
  clear_model_run_output(
    "baseline_regular",
    "baseline_regular_plots",
    "baseline_regular_plot_download"
  )
  clear_model_run_output(
    "baseline_seasonal",
    "baseline_seasonal_plots",
    "baseline_seasonal_plot_download"
  )
  clear_model_run_output(
    "baseline_opt",
    "baseline_opt_plots",
    "baseline_opt_plot_download"
  )
  clear_model_run_output("inla", "inla_plots", "inla_plot_download")
  clear_model_run_output("copycat", "copycat_plots", "copycat_plot_download")
  clear_model_run_output("newgbqr", "newgbqr_plots", "newgbqr_plot_download")
  clear_model_run_output("starima", "starima_plots", "starima_plot_download")
  clear_model_run_output("calcopycat", "calcopycat_plots", "calcopycat_plot_download")
  clear_model_run_output("fourcat", "fourcat_plots", "fourcat_plot_download")
  clear_model_run_output("ensemble", "ensemble_plots", "ensemble_plot_download")
  rv$ensemble_members <- NULL
  rv$ensemble_method <- NULL
}

run_baseline_regular_model <- function(show_progress = TRUE) {
  req(rv$raw_data)
  prepare_forecast_run("baseline_regular")
  with_optional_model_progress("Regular Baseline", show_progress, {
    model_progress(0.3, "Fitting model...", show_progress)

    results <- fit_process_baseline_flat(
      df = fcast_data(),
      weeks_ahead = fcast_horizon(),
      quantiles_needed = rv$quantiles_needed,
      data_type = data_type()
    )

    formatted <- format_forecasts(
      forecast_df = results,
      model_name = "Regular Baseline",
      data_df = fcast_data(),
      data_to_drop = input$data_to_drop,
      forecast_date = input$forecast_date,
      forecast_output = input$forecast_output,
      data_type = data_type()
    )

    rv$baseline_regular <- formatted
    model_progress(0.8, "Plotting results...", show_progress)

    plot_grid_obj <- build_model_plot(
      formatted,
      "Forecast with the Regular Baseline model."
    )
    plot_path <- paste0(
      session_plot_dir, "/plot-baseline_regular_",
      get_reference_date_label(formatted),
      ".png"
    )

    output$baseline_regular_plots <- renderPlot({
      save_model_plot_png(plot_path, plot_grid_obj)
      enable("baseline_regular_plot_download")
      plot_grid_obj
    })

    output$baseline_regular_plot_download <- downloadHandler(
      filename = function() basename(plot_path),
      content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
    )

    model_progress(1, "Done", show_progress)
    invisible(formatted)
  })
}

run_baseline_seasonal_model <- function(show_progress = TRUE) {
  req(rv$raw_data)
  prepare_forecast_run("baseline_seasonal")
  with_optional_model_progress("Seasonal Baseline", show_progress, {
    model_progress(0.3, "Fitting model...", show_progress)

    results <- fit_process_baseline_seasonal(
      clean_data = fcast_data(),
      fcast_horizon = fcast_horizon(),
      quantiles_needed = rv$quantiles_needed,
      seasonality = input$seasonality,
      data_type = data_type(),
      anchor = isTRUE(input$seasonal_follow_level),
      recalibrate = isTRUE(input$seasonal_follow_level) && isTRUE(input$seasonal_recalibrate)
    )

    formatted <- format_forecasts(
      forecast_df = results,
      model_name = "Seasonal Baseline",
      data_df = fcast_data(),
      data_to_drop = input$data_to_drop,
      forecast_date = input$forecast_date,
      forecast_output = input$forecast_output,
      data_type = data_type()
    )

    rv$baseline_seasonal <- formatted
    model_progress(0.8, "Plotting results...", show_progress)

    plot_grid_obj <- build_model_plot(
      formatted,
      "Forecast with the Seasonal Baseline model."
    )
    plot_path <- paste0(
      session_plot_dir, "/plot-baseline_seasonal_",
      get_reference_date_label(formatted),
      ".png"
    )

    output$baseline_seasonal_plots <- renderPlot({
      save_model_plot_png(plot_path, plot_grid_obj)
      enable("baseline_seasonal_plot_download")
      plot_grid_obj
    })

    output$baseline_seasonal_plot_download <- downloadHandler(
      filename = function() basename(plot_path),
      content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
    )

    model_progress(1, "Done", show_progress)
    invisible(formatted)
  })
}

run_baseline_opt_model <- function(show_progress = TRUE) {
  req(rv$raw_data)
  prepare_forecast_run("baseline_opt")
  with_optional_model_progress("Opt Baseline", show_progress, {
    model_progress(0.3, "Fitting model...", show_progress)

    results <- fit_process_baseline_flat(
      df = fcast_data(),
      weeks_ahead = fcast_horizon(),
      quantiles_needed = rv$quantiles_needed,
      window_size = 8,
      data_type = data_type()
    )

    formatted <- format_forecasts(
      forecast_df = results,
      model_name = "Opt Baseline",
      data_df = fcast_data(),
      data_to_drop = input$data_to_drop,
      forecast_date = input$forecast_date,
      forecast_output = input$forecast_output,
      data_type = data_type()
    )

    rv$baseline_opt <- formatted
    model_progress(0.8, "Plotting results...", show_progress)

    plot_grid_obj <- build_model_plot(
      formatted,
      "Forecast with the Opt Baseline model."
    )
    plot_path <- paste0(
      session_plot_dir, "/plot-baseline_opt_",
      get_reference_date_label(formatted),
      ".png"
    )

    output$baseline_opt_plots <- renderPlot({
      save_model_plot_png(plot_path, plot_grid_obj)
      enable("baseline_opt_plot_download")
      plot_grid_obj
    })

    output$baseline_opt_plot_download <- downloadHandler(
      filename = function() basename(plot_path),
      content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
    )

    model_progress(1, "Done", show_progress)
    invisible(formatted)
  })
}

run_inla_model <- function(
  forecast_uncertainty = input_or_default(input$forecast_uncertainty_parameter, "default"),
  use_offset = input_or_default(input$use_population_column, "No") == "Yes",
  interaction = input_or_default(input$inla_interaction, "exchangeable"),
  seasonal = input_or_default(input$inla_seasonal, "shared"),
  show_progress = TRUE
) {
  req(rv$raw_data)
  prepare_forecast_run("inla")
  with_optional_model_progress("INFLAenza", show_progress, {
    model_progress(0.3, "Fitting model...", show_progress)

    results <- fit_process_inla(
      df = fcast_data(),
      weeks_ahead = fcast_horizon(),
      quantiles_needed = rv$quantiles_needed,
      forecast_uncertainty = forecast_uncertainty,
      use_offset = isTRUE(use_offset),
      interaction = interaction,
      neighbor_graph = rv$neighbor_graph,
      seasonal = seasonal,
      season_groups = rv$season_groups,
      data_type = data_type()
    )

    formatted <- format_forecasts(
      forecast_df = results,
      model_name = "INFLAenza",
      data_df = fcast_data(),
      data_to_drop = input$data_to_drop,
      forecast_date = input$forecast_date,
      forecast_output = input$forecast_output,
      data_type = data_type(),
      growth_cap = isTRUE(input$limit_growth)
    )

    # fit_process_inla() falls back to "exchangeable" when a spatial fit was
    # asked for but no usable graph covers the groups. That fallback is
    # signalled by an attribute rather than a warning(), because a warning in a
    # Shiny reactive only reaches the console -- and a silent fallback would
    # leave the user believing they had fit a spatial model.
    seasonal_used <- attr(results, "seasonal_used")
    if (!is.null(seasonal_used) && !identical(seasonal_used, seasonal)) {
      showNotification(
        paste0(
          "INFLAenza: the uploaded seasonal grouping does not distinguish these ",
          "target groups, so '", seasonal, "' was replaced by '", seasonal_used,
          "'. Upload a seasonal grouping in Research → INFLAenza to fit separate curves."
        ),
        type = "warning",
        duration = 12
      )
    }

    interaction_used <- attr(results, "interaction_used")
    if (!is.null(interaction_used) && !identical(interaction_used, interaction)) {
      showNotification(
        paste0(
          "INFLAenza: no usable neighbor graph for these target groups, so the ",
          "'", interaction, "' structure was replaced by '", interaction_used,
          "'. Upload a neighbor graph in Research → INFLAenza to fit the spatial model."
        ),
        type = "warning",
        duration = 12
      )
    }

    rv$inla <- formatted
    model_progress(0.8, "Plotting results...", show_progress)

    plot_grid_obj <- build_model_plot(
      formatted,
      "Forecast with the INFLAenza model."
    )
    plot_path <- paste0(
      session_plot_dir, "/plot-inla_",
      get_reference_date_label(formatted),
      ".png"
    )

    output$inla_plots <- renderPlot({
      save_model_plot_png(plot_path, plot_grid_obj)
      enable("inla_plot_download")
      plot_grid_obj
    })

    output$inla_plot_download <- downloadHandler(
      filename = function() basename(plot_path),
      content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
    )

    model_progress(1, "Done", show_progress)
    invisible(formatted)
  })
}

run_copycat_model <- function(
  recent_weeks_touse = input_or_default(input$recent_weeks_touse, 100),
  resp_week_range = input_or_default(input$resp_week_range, 2),
  share_groups = input_or_default(input$copycat_share_groups, "shared") == "shared",
  weight_exponent = input_or_default(input$copycat_weight_exponent, 2),
  add_poisson_noise = input_or_default(input$copycat_poisson_noise, "Yes") == "Yes",
  points_per_knot = input_or_default(input$copycat_points_per_knot, 5),
  max_matches = input_or_default(input$copycat_max_matches, NA),
  noise_dispersion = input_or_default(input$copycat_noise_dispersion, 100),
  show_progress = TRUE
) {
  weight_exponent <- as.integer(round(as.numeric(weight_exponent)))[1]
  if (is.na(weight_exponent)) weight_exponent <- 2L
  weight_exponent <- min(max(weight_exponent, 1L), 3L)

  points_per_knot <- as.integer(round(as.numeric(points_per_knot)))[1]
  if (is.na(points_per_knot)) points_per_knot <- 5L
  points_per_knot <- min(max(points_per_knot, 3L), 6L)

  ## A blank/invalid field means "use every eligible historical match" --
  ## the same as this model's long-standing default before the cap was
  ## user-tunable.
  max_matches <- suppressWarnings(as.numeric(max_matches))[1]
  if (is.na(max_matches) || max_matches < 1) {
    max_matches <- Inf
  } else {
    max_matches <- floor(max_matches)
  }

  req(rv$raw_data)
  prepare_forecast_run("copycat")
  with_optional_model_progress("Spline Copycat", show_progress, {
    model_progress(0.3, "Fitting model...", show_progress)

    results <- fit_process_copycat(
      df = fcast_data(),
      fcast_horizon = fcast_horizon(),
      quantiles_needed = rv$quantiles_needed,
      recent_weeks_touse = recent_weeks_touse,
      resp_week_range = resp_week_range,
      seasonality = input$seasonality,
      share_groups = isTRUE(share_groups),
      weight_exponent = weight_exponent,
      add_poisson_noise = isTRUE(add_poisson_noise),
      points_per_knot = points_per_knot,
      max_matches = max_matches,
      data_type = data_type(),
      noise_dispersion = noise_dispersion
    )

    formatted <- format_forecasts(
      forecast_df = results,
      model_name = "Spline Copycat",
      data_df = fcast_data(),
      data_to_drop = input$data_to_drop,
      forecast_date = input$forecast_date,
      forecast_output = input$forecast_output,
      data_type = data_type(),
      growth_cap = isTRUE(input$limit_growth)
    )

    rv$copycat <- formatted
    model_progress(0.8, "Plotting results...", show_progress)

    plot_grid_obj <- build_model_plot(
      formatted,
      "Forecast with the Spline Copycat model."
    )
    plot_path <- paste0(
      session_plot_dir, "/plot-copycat_",
      get_reference_date_label(formatted),
      ".png"
    )

    output$copycat_plots <- renderPlot({
      save_model_plot_png(plot_path, plot_grid_obj)
      enable("copycat_plot_download")
      plot_grid_obj
    })

    output$copycat_plot_download <- downloadHandler(
      filename = function() basename(plot_path),
      content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
    )

    model_progress(1, "Done", show_progress)
    invisible(formatted)
  })
}

run_calcopycat_model <- function(
  recent_weeks_touse = input_or_default(input$recent_weeks_touse_cal, 12),
  resp_week_range = input_or_default(input$resp_week_range_cal, 2),
  share_groups = input_or_default(input$calcopycat_share_groups, "shared") == "shared",
  level_matching = isTRUE(input$calcopycat_level_matching),
  show_progress = TRUE
) {
  req(rv$raw_data)
  prepare_forecast_run("calcopycat")
  with_optional_model_progress("Copycat", show_progress, {
    model_progress(0.3, "Fitting model...", show_progress)

    results <- fit_process_calcopycat(
      df = fcast_data(),
      fcast_horizon = fcast_horizon(),
      quantiles_needed = rv$quantiles_needed,
      recent_weeks_touse = recent_weeks_touse,
      resp_week_range = resp_week_range,
      share_groups = isTRUE(share_groups),
      level_matching = isTRUE(level_matching),
      seasonality = input$seasonality,
      data_type = data_type()
    )

    formatted <- format_forecasts(
      forecast_df = results,
      model_name = "Copycat",
      data_df = fcast_data(),
      data_to_drop = input$data_to_drop,
      forecast_date = input$forecast_date,
      forecast_output = input$forecast_output,
      data_type = data_type(),
      growth_cap = isTRUE(input$limit_growth)
    )

    rv$calcopycat <- formatted
    model_progress(0.8, "Plotting results...", show_progress)

    plot_grid_obj <- build_model_plot(
      formatted,
      "Forecast with the Copycat model."
    )
    plot_path <- paste0(
      session_plot_dir, "/plot-calcopycat_",
      get_reference_date_label(formatted),
      ".png"
    )

    output$calcopycat_plots <- renderPlot({
      save_model_plot_png(plot_path, plot_grid_obj)
      enable("calcopycat_plot_download")
      plot_grid_obj
    })

    output$calcopycat_plot_download <- downloadHandler(
      filename = function() basename(plot_path),
      content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
    )

    model_progress(1, "Done", show_progress)
    invisible(formatted)
  })
}

run_newgbqr_model <- function(
  model_type = input_or_default(input$newgbqr_model_type, "global"),
  num_bags = input_or_default(input$newgbqr_num_bags, 50L),
  fit_method = input_or_default(input$newgbqr_fit_method, "fast"),
  show_progress = TRUE
) {
  num_bags <- as.integer(num_bags)[1]
  if (is.na(num_bags)) {
    num_bags <- 50L
  }
  num_bags <- min(max(num_bags, 10L), 100L)

  req(rv$raw_data)
  prepare_forecast_run("newgbqr")
  with_optional_model_progress("flexGBQR", show_progress, {
    if (isTRUE(show_progress)) {
      setProgress(value = 0.05, detail = "Preparing features...")
    }

    results <- fit_process_flexgbqr(
      clean_data = fcast_data(),
      fit_method = fit_method,
      fcast_horizon = fcast_horizon(),
      quantiles_needed = rv$quantiles_needed,
      num_bags = num_bags,
      bag_frac_samples = 0.7,
      nrounds = 100,
      seasonality = input$seasonality,
      model_type = model_type,
      data_type = data_type(),
      progress_callback = function(completed, total, detail) {
        if (isTRUE(show_progress) && total > 0) {
          setProgress(
            value = 0.05 + 0.7 * completed / total,
            detail = detail
          )
        }
      }
    )

    formatted <- format_forecasts(
      forecast_df = results,
      model_name = "flexGBQR",
      data_df = fcast_data(),
      data_to_drop = input$data_to_drop,
      forecast_date = input$forecast_date,
      forecast_output = input$forecast_output,
      data_type = data_type(),
      growth_cap = isTRUE(input$limit_growth)
    )

    rv$newgbqr <- formatted
    if (isTRUE(show_progress)) {
      setProgress(value = 0.8, detail = "Plotting results...")
    }

    plot_grid_obj <- build_model_plot(
      formatted,
      "Forecast with the flexGBQR model."
    )
    plot_path <- paste0(
      session_plot_dir, "/plot-newgbqr_",
      get_reference_date_label(formatted),
      ".png"
    )

    output$newgbqr_plots <- renderPlot({
      save_model_plot_png(plot_path, plot_grid_obj)
      enable("newgbqr_plot_download")
      plot_grid_obj
    })

    output$newgbqr_plot_download <- downloadHandler(
      filename = function() basename(plot_path),
      content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
    )

    if (isTRUE(show_progress)) {
      setProgress(value = 1, detail = "Done")
    }
    invisible(formatted)
  })
}


run_fourcat_model <- function(
  seeds = default_model_settings()$fourcat$seeds,
  show_progress = TRUE
) {
  req(rv$raw_data)
  prepare_forecast_run("fourcat")
  with_optional_model_progress("FourCAT", show_progress, {
    model_progress(0.1, "Wrangling data...", show_progress)
    model_progress(0.3, "Running inference (3 seeds)...", show_progress)

    results <- tryCatch(
      fit_process_fourcat(
        clean_data = fcast_data(),
        fcast_horizon = fcast_horizon(),
        quantiles_needed = rv$quantiles_needed,
        zone = input$seasonality,
        seeds = seeds,
        data_type = data_type()
      ),
      error = function(e) {
        rv$fourcat <- NULL
        disable("fourcat_plot_download")
        showNotification(
          paste("FourCAT failed:", conditionMessage(e)),
          type = "error",
          duration = NULL
        )
        output$fourcat_plots <- renderPlot({
          ggplot() +
            annotate(
              "text",
              x = 0,
              y = 0,
              label = paste(
                "FourCAT failed for this run.",
                "Check the error notification for details.",
                sep = "\n"
              ),
              size = 5
            ) +
            theme_void()
        })
        return(NULL)
      }
    )
    if (is.null(results)) {
      return(invisible(NULL))
    }

    formatted <- format_forecasts(
      forecast_df = results,
      model_name = "FourCAT",
      data_df = fcast_data(),
      data_to_drop = input$data_to_drop,
      forecast_date = input$forecast_date,
      forecast_output = input$forecast_output,
      data_type = data_type(),
      growth_cap = isTRUE(input$limit_growth)
    )

    rv$fourcat <- formatted
    model_progress(0.8, "Plotting results...", show_progress)

    plot_grid_obj <- build_model_plot(
      formatted,
      "Forecast with the FourCAT model."
    )
    plot_path <- paste0(
      session_plot_dir, "/plot-fourcat_",
      get_reference_date_label(formatted),
      ".png"
    )

    output$fourcat_plots <- renderPlot({
      save_model_plot_png(plot_path, plot_grid_obj)
      enable("fourcat_plot_download")
      plot_grid_obj
    })

    output$fourcat_plot_download <- downloadHandler(
      filename = function() basename(plot_path),
      content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
    )

    model_progress(1, "Done", show_progress)
    invisible(formatted)
  })
}

run_starima_model <- function(show_progress = TRUE) {
  req(rv$raw_data)
  prepare_forecast_run("starima")
  with_optional_model_progress("STArima", show_progress, {
    model_progress(0.2, "Decomposing seasonality...", show_progress)

    results <- fit_process_starima(
      clean_data = fcast_data(),
      fcast_horizon = fcast_horizon(),
      quantiles_needed = rv$quantiles_needed,
      origin_date = get_reference_date(
        data_df = fcast_data(),
        forecast_date = input$forecast_date
      ),
      data_type = data_type()
    )

    formatted <- format_forecasts(
      forecast_df = results,
      model_name = "STArima",
      data_df = fcast_data(),
      data_to_drop = input$data_to_drop,
      forecast_date = input$forecast_date,
      forecast_output = input$forecast_output,
      data_type = data_type(),
      growth_cap = isTRUE(input$limit_growth)
    )

    rv$starima <- formatted
    model_progress(0.8, "Plotting results...", show_progress)

    plot_grid_obj <- build_model_plot(
      formatted,
      "Forecast with the STArima model."
    )
    plot_path <- paste0(
      session_plot_dir, "/plot-starima_",
      get_reference_date_label(formatted),
      ".png"
    )

    output$starima_plots <- renderPlot({
      save_model_plot_png(plot_path, plot_grid_obj)
      enable("starima_plot_download")
      plot_grid_obj
    })

    output$starima_plot_download <- downloadHandler(
      filename = function() basename(plot_path),
      content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
    )

    model_progress(1, "Done", show_progress)
    invisible(formatted)
  })
}

run_default_model_suite <- function() {
  req(rv$raw_data, isTRUE(rv$valid_data))
  if (!is_valid_weeks_ahead(input$forecast_horizon)) {
    showNotification(weeks_ahead_message, type = "error")
    return(invisible(NULL))
  }

  model_steps <- list(
    list(id = "baseline_regular", name = "Regular Baseline", run = function() run_baseline_regular_model(show_progress = FALSE)),
    list(id = "baseline_seasonal", name = "Seasonal Baseline", run = function() run_baseline_seasonal_model(show_progress = FALSE)),
    list(id = "baseline_opt", name = "Opt Baseline", run = function() run_baseline_opt_model(show_progress = FALSE)),
    list(id = "inla", name = "INFLAenza", run = function() run_inla_model(show_progress = FALSE)),
    list(id = "calcopycat", name = "Copycat", run = function() run_calcopycat_model(show_progress = FALSE)),
    list(id = "newgbqr", name = "flexGBQR", run = function() run_newgbqr_model(show_progress = FALSE)),
    list(id = "starima", name = "STArima", run = function() run_starima_model(show_progress = FALSE)),
    list(
      id = "ensemble",
      name = "Ensemble",
      run = function() {
        combined <- combined_results()
        if (is.null(combined) || nrow(combined) == 0) {
          stop("No model forecasts are available to ensemble.")
        }

        all_models <- combined |>
          dplyr::distinct(model) |>
          dplyr::pull(model) |>
          as.character()
        all_models <- setdiff(all_models, "Ensemble")

        # Default ensemble membership: every model that actually produced a
        # forecast this run, excluding baselines -- same "selectable, just not
        # the default" policy as the live Ensemble tab and the retrospective
        # panel. Method defaults to median.
        default_members <- intersect(all_models[!grepl("Baseline", all_models, ignore.case = TRUE)],
          rv$run_all_results$model[rv$run_all_results$status == "Complete"])

        if (length(default_members) < 2) {
          stop("At least two non-baseline models must succeed before a default ensemble can be built.")
        }

        default_method <- "median"

        # Keep the Ensemble tab's own controls in sync with what "Run All"
        # actually built, so a user who checks that tab afterward sees it.
        updateSelectizeInput(
          session, "ensemble_models",
          choices = all_models, selected = default_members, server = TRUE
        )
        updateRadioButtons(session, "ensemble_method", selected = default_method)

        result <- run_and_render_ensemble(members = default_members, method = default_method)
        if (is.null(result)) {
          stop("The default ensemble could not be built from the successfully run models.")
        }
      }
    )
  )

  # Keep only what the user ticked. Filtering rather than reordering preserves
  # the declaration order, which matters: the Ensemble is declared last because
  # it combines whatever the earlier steps produced.
  selected_ids <- input$run_all_models
  if (length(selected_ids) == 0) {
    showNotification("Choose at least one model under Customize models.", type = "warning")
    return(invisible(NULL))
  }
  selected_ids <- c(selected_ids, "ensemble")
  model_steps <- Filter(function(step) step$id %in% selected_ids, model_steps)

  if (length(model_steps) == 0) {
    showNotification("Select at least one model to run.", type = "warning")
    return(invisible(NULL))
  }

  rv$batch_running <- TRUE
  on.exit({ rv$batch_running <- FALSE }, add = TRUE)
  rv$run_all_results <- tibble(
    model = vapply(model_steps, `[[`, character(1), "name"),
    status = "Pending",
    message = ""
  )
  clear_default_model_suite_outputs()

  disable("run_all_default_models")
  on.exit(enable("run_all_default_models"), add = TRUE)

  withProgress(message = "Generating forecast", value = 0, {
    total <- length(model_steps)

    for (i in seq_along(model_steps)) {
      step <- model_steps[[i]]
      rv$run_all_results$status[i] <- "Running"
      rv$run_all_results$message[i] <- ""
      incProgress(0, detail = sprintf("Running %s (model %d of %d)", step$name, i, total))

      if (identical(step$id, "ensemble") && sum(rv$run_all_results$status == "Complete" &
          !grepl("Baseline", rv$run_all_results$model, ignore.case = TRUE)) < 2L) {
        rv$run_all_results$status[i] <- "Not available"
        rv$run_all_results$message[i] <- "Needs at least two successful non-baseline models. Individual forecasts remain available."
        incProgress(1 / total)
        next
      }
      result <- tryCatch(
        {
          step$run()
          list(status = "Complete", message = "")
        },
        error = function(e) {
          msg <- conditionMessage(e)
          if (inherits(e, "shiny.silent.error") || !nzchar(msg)) {
            msg <- "A required setting or input was missing. Check the model's settings under Research and try again."
          }
          list(status = "Failed", message = msg)
        }
      )

      rv$run_all_results$status[i] <- result$status
      rv$run_all_results$message[i] <- result$message
      incProgress(1 / total)
    }
  })

  bslib::nav_select("forecast_nav", "results", session = session)
  invisible(rv$run_all_results)
}

observeEvent(input$run_all_default_models, {
  run_default_model_suite()
})

run_status_markup <- function() {
  results <- rv$run_all_results
  if (is.null(results) || nrow(results) == 0) {
    return(NULL)
  }

  status_class <- if (all(results$status == "Complete")) {
    "alert alert-success"
  } else if (any(results$status == "Failed")) {
    "alert alert-warning"
  } else {
    "alert alert-info"
  }

  tags$div(
    class = status_class,
    style = "padding:8px 12px; margin-top:8px; margin-bottom:8px;",
    tags$strong("Forecast progress"),
    tags$ul(
      style = "margin-bottom:0; padding-left:18px;",
      lapply(seq_len(nrow(results)), function(i) {
        msg <- if (nzchar(results$message[i])) {
          paste0(": ", results$message[i])
        } else {
          ""
        }

        tags$li(paste0(results$model[i], " - ", results$status[i], msg))
      })
    )
  )
}
output$run_all_status_ui <- renderUI(run_status_markup())
output$forecast_run_status_ui <- renderUI(run_status_markup())


# Select All / Clear All for the Data tab's model picker, mirroring the
# equivalent buttons on the retrospective tab.
observeEvent(input$select_all_run_models, {
  updateCheckboxGroupInput(
    session, "run_all_models",
    selected = unname(run_all_model_choices)
  )
})

observeEvent(input$clear_all_run_models, {
  updateCheckboxGroupInput(
    session, "run_all_models",
    selected = character(0)
  )
})
