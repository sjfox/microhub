# Shared model runners ========================================================
#
# Weekly forecasts run model configurations (R/model_configs.R): one model
# with its settings, under the name shown in results and exports. Results are
# kept per configuration in rv$model_results[[config id]]. The Research tabs
# run one configuration at a time and show it in that model's plot.

input_or_default <- function(value, default) {
  if (is.null(value) || length(value) == 0) {
    return(default)
  }

  value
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

# `title`: the model's name, at the top. `groups`: draw only these target
# groups (default: all of them). With datasets, one dataset is drawn
# (`dataset`, default the first), under its own seasonal zone, and named in
# the subtitle with `note` (such as "Page 1 of 2.").
build_model_plot <- function(forecast_df, title, groups = NULL, dataset = NULL, note = NULL) {
  subtitle <- note
  data_df <- plot_data()
  zone <- input$seasonality
  datasets <- dataset_values(forecast_df)
  if (length(datasets) > 0) {
    dataset <- if (!is.null(dataset) && dataset %in% datasets) dataset else datasets[[1]]
    forecast_df <- dataset_slice(forecast_df, dataset)
    data_df <- dataset_slice(data_df, dataset)
    zone <- forecast_datasets$zones()[[dataset]] %||% zone
    subtitle <- paste(c(paste0("Dataset: ", dataset, "."), note), collapse = " ")
  }
  if (!is.null(groups)) {
    forecast_df <- forecast_df[as.character(forecast_df$target_group) %in% groups, , drop = FALSE]
    data_df <- data_df[as.character(data_df$target_group) %in% groups, , drop = FALSE]
  }
  plot_forecasts(
    forecast_df = forecast_df,
    data_df = data_df,
    seasonality = zone,
    title = title,
    subtitle = subtitle
  )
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

# Target-group picker for a Results forecast plot: previous / next buttons
# around a list of groups, with "All groups" first when there are few enough
# to draw together (R/plot.R). Draws `<id>_ui`; hidden with a single group.
# Returns a reactive with the groups to draw.
target_group_picker <- function(id, groups, label = "Target group") {
  prev_id <- paste0("previous_", id)
  next_id <- paste0("next_", id)
  output[[paste0(id, "_ui")]] <- renderUI({
    g <- groups()
    if (length(g) <= 1) return(NULL)
    choices <- target_group_choices(g)
    current <- isolate(input[[id]])
    selected <- if (!is.null(current) && current %in% choices) current else unname(choices[[1]])
    tags$div(class = "target-group-picker",
      tags$label(class = "control-label", `for` = id, label),
      layout_columns(col_widths = c(2, 8, 2), class = "mb-2",
        actionButton(prev_id, NULL, icon = icon("chevron-left"), width = "100%", title = "Previous"),
        selectizeInput(id, NULL, choices = choices, selected = selected, width = "100%"),
        actionButton(next_id, NULL, icon = icon("chevron-right"), width = "100%", title = "Next")))
  })
  move <- function(step) {
    choices <- unname(target_group_choices(groups()))
    at <- match(input[[id]], choices)
    if (is.na(at)) at <- 1L
    updateSelectizeInput(session, id, selected = choices[[(at - 1L + step) %% length(choices) + 1L]])
  }
  observeEvent(input[[prev_id]], move(-1L))
  observeEvent(input[[next_id]], move(1L))
  reactive(resolve_target_group_choice(input[[id]], groups()))
}

clear_model_run_output <- function(rv_key, plot_output_id, download_button_id) {
  rv[[rv_key]] <- NULL
  output[[plot_output_id]] <- renderPlot(NULL)
  disable(download_button_id)
}

# Every model has an Explore models plot (FourCAT's lives under Development).
research_plot_model_ids <- names(model_catalog())

clear_research_plots <- function() {
  rv$research_plot_label <- list()
  for (model_id in research_plot_model_ids) {
    output[[paste0(model_id, "_plots")]] <- renderPlot(NULL)
    disable(paste0(model_id, "_plot_download"))
  }
}

clear_default_model_suite_outputs <- function() {
  rv$model_results <- list()
  rv$last_generate_ids <- NULL
  clear_research_plots()
  clear_model_run_output("ensemble", "ensemble_plots", "ensemble_plot_download")
  rv$ensemble_members <- NULL
  rv$ensemble_method <- NULL
}

# The configurations behind the stored forecasts, in table order, ticked for
# Generate forecast: what Export > Model settings used (.json) saves.
forecast_model_configs_used <- function() {
  results <- model_results_in_order()
  rows <- lapply(names(results), function(id) {
    config <- attr(results[[id]], "microhub_config")
    if (is.null(config)) config <- model_configs()[model_configs()$id == id, , drop = FALSE]
    if (NROW(config) == 0 || !has_forecast_rows(results[[id]])) return(NULL)
    config$forecast <- TRUE
    config$compare <- FALSE
    config
  })
  dplyr::bind_rows(empty_model_configs(), dplyr::bind_rows(rows))
}

# Stored forecasts in configuration-table order (so baselines come first).
model_results_in_order <- function() {
  results <- rv$model_results
  if (length(results) == 0) return(list())
  order_ids <- intersect(model_configs()$id, names(results))
  results[c(order_ids, setdiff(names(results), order_ids))]
}

show_research_plot <- function(config, formatted) {
  model_id <- config$model_id
  rv$research_plot_label[[model_id]] <- config$label
  plot_grid_obj <- build_model_plot(formatted, config$label)
  plot_path <- file.path(session_plot_dir, paste0(
    "plot-", gsub("[^a-z0-9]+", "_", tolower(config$label)), "_", get_reference_date_label(formatted), ".png"
  ))
  output[[paste0(model_id, "_plots")]] <- renderPlot({
    save_model_plot_png(plot_path, plot_grid_obj)
    enable(paste0(model_id, "_plot_download"))
    plot_grid_obj
  }, res = FORECAST_PLOT_SCREEN_RES)
  output[[paste0(model_id, "_plot_download")]] <- downloadHandler(
    filename = function() basename(plot_path),
    content = function(file) { req(forecasts_current()); file.copy(plot_path, file, overwrite = TRUE) }
  )
}

# INFLAenza falls back when a spatial or seasonal-group fit was asked for but
# the uploaded file cannot support it. The fit flags that with attributes
# rather than warning(), which would only reach the console.
notify_inla_fallbacks <- function(results, params, label) {
  seasonal_used <- attr(results, "seasonal_used")
  if (!is.null(seasonal_used) && !identical(seasonal_used, params$seasonal)) {
    showNotification(paste0(
      label, ": the uploaded seasonal grouping does not distinguish these target groups, so '",
      params$seasonal, "' was replaced by '", seasonal_used,
      "'. Upload a seasonal grouping in Real-time forecast › Explore models › INFLAenza to fit separate curves."
    ), type = "warning", duration = 12)
  }
  interaction_used <- attr(results, "interaction_used")
  if (!is.null(interaction_used) && !identical(interaction_used, params$interaction)) {
    showNotification(paste0(
      label, ": no usable neighbor graph for these target groups, so the '", params$interaction,
      "' structure was replaced by '", interaction_used,
      "'. Upload a neighbor graph in Real-time forecast › Explore models › INFLAenza to fit the spatial model."
    ), type = "warning", duration = 12)
  }
}

# Fits one configuration (a one-row tibble from model_configs()) on the
# weekly-forecast data and stores it under its id. With datasets, it is fit
# on each dataset separately (its own zone and data type, and only its own
# rows), and the forecasts are stored together with a dataset column. A
# dataset that fails fails the configuration, naming the dataset.
run_model_config <- function(config, show_progress = TRUE) {
  req(rv$raw_data)
  stopifnot(nrow(config) == 1)
  params <- config$params[[1]]
  runs <- forecast_runs()
  if (identical(params$interaction, "besagproper")) {
    uncovered <- datasets_without_neighbor_graph(rv$neighbor_graph, rv$raw_data)
    if (length(uncovered) > 0) stop(spatial_datasets_message(uncovered), call. = FALSE)
  }
  prepare_forecast_run(config$id)
  with_optional_model_progress(config$label, show_progress, {
    model_progress(0.2, "Fitting model...", show_progress)
    formatted <- dplyr::bind_rows(lapply(seq_along(runs), function(i) {
      run <- runs[[i]]
      train <- fcast_data_for(run)
      progress_callback <- if (isTRUE(show_progress) && identical(config$model_id, "newgbqr")) {
        function(completed, total, detail) {
          if (total > 0) setProgress(value = 0.2 + 0.6 * ((i - 1) + completed / total) / length(runs), detail = detail)
        }
      }
      label <- if (is.null(run$name)) config$label else paste0(config$label, " (", run$name, ")")
      one <- tryCatch({
        results <- fit_model_config(
          config$model_id, params,
          train_data = train,
          horizon = fcast_horizon(),
          quantiles_needed = rv$quantiles_needed,
          seasonality = run$zone,
          data_type = run$data_type,
          neighbor_graph = rv$neighbor_graph,
          season_groups = rv$season_groups,
          origin_date = get_reference_date(data_df = train, forecast_date = input$forecast_date),
          progress_callback = progress_callback
        )
        if (identical(config$model_id, "inla")) notify_inla_fallbacks(results, params, label)
        format_forecasts(
          forecast_df = results,
          model_name = config$label,
          data_df = train,
          data_to_drop = input$data_to_drop,
          forecast_date = input$forecast_date,
          forecast_output = input$forecast_output,
          data_type = run$data_type,
          growth_cap = !model_is_baseline(config$model_id) && isTRUE(input$limit_growth)
        )
      }, error = function(e) {
        if (is.null(run$name) || inherits(e, "shiny.silent.error")) stop(e)
        stop(paste0("Dataset ", run$name, ": ", conditionMessage(e)), call. = FALSE)
      })
      if (is.null(run$name)) one else dplyr::mutate(one, !!DATASET_COL := run$name, .before = 1)
    }))
    # The settings that produced this forecast, for Export > Model settings
    # used (.json), even if the configuration is edited afterwards.
    attr(formatted, "microhub_config") <- config
    rv$model_results[[config$id]] <- formatted
    model_progress(0.8, "Plotting results...", show_progress)
    show_research_plot(config, formatted)
    model_progress(1, "Done", show_progress)
    invisible(formatted)
  })
}

# Research tabs: run the configuration picked on that model's tab. Errors are
# shown rather than ending the Shiny observer.
run_research_model <- function(model_id) {
  config <- research_selected_config(model_id)
  if (is.null(config)) {
    showNotification(paste("Add a", model_plain_label(model_id), "configuration first."), type = "warning")
    return(invisible(NULL))
  }
  tryCatch(run_model_config(config), error = function(e) {
    if (inherits(e, "shiny.silent.error")) return(invisible(NULL))
    showNotification(paste0(config$label, " failed: ", conditionMessage(e)), type = "error", duration = NULL)
    invisible(NULL)
  })
}

# Kept for scripts and tests: run a model's Research-tab configuration.
run_baseline_regular_model <- function(show_progress = TRUE) run_model_config(research_selected_config("baseline_regular"), show_progress)

run_default_model_suite <- function() {
  req(rv$raw_data, isTRUE(rv$valid_data))
  if (!is_valid_weeks_ahead(input$forecast_horizon)) {
    showNotification(weeks_ahead_message, type = "error")
    return(invisible(NULL))
  }

  configs <- model_configs()
  configs <- configs[configs$forecast, , drop = FALSE]
  if (nrow(configs) == 0) {
    showNotification("Tick at least one model configuration under Models to run.", type = "warning")
    return(invisible(NULL))
  }

  model_steps <- lapply(seq_len(nrow(configs)), function(i) {
    config <- configs[i, ]
    list(id = config$id, name = config$label, baseline = model_is_baseline(config$model_id),
         run = function() run_model_config(config, show_progress = FALSE))
  })
  model_steps[[length(model_steps) + 1]] <- list(
    id = "ensemble", name = "Combined forecast", baseline = FALSE,
    run = function() {
      combined <- combined_results()
      if (is.null(combined) || nrow(combined) == 0) {
        stop("No model forecasts are available to combine.")
      }
      all_models <- setdiff(as.character(unique(combined$model)), "Ensemble")

      # Default ensemble membership: one configuration per standard model
      # (the first in the table) among those that produced a forecast this
      # run (default_ensemble_members(), R/model_configs.R). Users can pick
      # other members under "Customize combined forecast". Method: median.
      done <- rv$run_all_results
      completed <- intersect(all_models, done$model[done$status == "Complete" & !done$baseline])
      default_members <- default_ensemble_members(completed, isolate(model_configs()))
      if (length(default_members) < 2) {
        stop("At least two non-baseline models must succeed before a combined forecast can be built.")
      }
      default_method <- "median"

      # Keep the Ensemble tab's own controls in sync with what Generate
      # forecast actually built, so a user who checks that tab sees it.
      updateSelectizeInput(session, "ensemble_models", choices = all_models, selected = default_members, server = TRUE)
      updateRadioButtons(session, "ensemble_method", selected = default_method)

      result <- run_and_render_ensemble(members = default_members, method = default_method)
      if (is.null(result)) {
        stop("The combined forecast could not be built from the successfully run models.")
      }
    }
  )

  rv$batch_running <- TRUE
  on.exit({ rv$batch_running <- FALSE }, add = TRUE)
  rv$run_all_results <- tibble(
    model = vapply(model_steps, `[[`, character(1), "name"),
    baseline = vapply(model_steps, `[[`, logical(1), "baseline"),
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
      incProgress(0, detail = sprintf("Running %s (%d of %d)", step$name, i, total))

      if (identical(step$id, "ensemble") && sum(rv$run_all_results$status == "Complete" &
          !rv$run_all_results$baseline) < 2L) {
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
            msg <- "A required setting or input was missing. Check the model's settings and try again."
          }
          list(status = "Failed", message = msg)
        }
      )

      rv$run_all_results$status[i] <- result$status
      rv$run_all_results$message[i] <- result$message
      incProgress(1 / total)
    }
  })

  # What this Generate run used, so a later change of ticks can be pointed out.
  rv$last_generate_ids <- configs$id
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
output$run_all_status_ui <- renderUI({
  # Results from an earlier setup are not this setup's progress.
  if (has_forecasts_in_memory(rv) && !forecasts_current()) return(NULL)
  run_status_markup()
})
output$forecast_run_status_ui <- renderUI(run_status_markup())
