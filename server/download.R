# Download tab ================================================================

normalize_download_format <- function(format) {
  if (is.null(format) || length(format) == 0 || is.na(format[[1]])) {
    return("csv")
  }

  format <- tolower(as.character(format)[[1]])
  if (identical(format, "parquet")) "parquet" else "csv"
}

download_file_extension <- function(format) {
  normalize_download_format(format)
}

sanitize_download_model_name <- function(model) {
  safe_name <- gsub("[^A-Za-z0-9]+", "_", as.character(model))
  safe_name <- gsub("^_+|_+$", "", safe_name)
  safe_name[is.na(safe_name) | nchar(safe_name) == 0] <- "model"
  substr(safe_name, 1, 80)
}

download_model_file_names <- function(models, reference_date_label, format) {
  safe_names <- make.unique(sanitize_download_model_name(models), sep = "_")
  paste0(
    safe_names,
    "_",
    reference_date_label,
    ".",
    download_file_extension(format)
  )
}

write_forecast_export <- function(df, path, format) {
  format <- normalize_download_format(format)

  if (identical(format, "parquet")) {
    if (!requireNamespace("arrow", quietly = TRUE)) {
      stop("The arrow package is required to export Parquet files.", call. = FALSE)
    }
    arrow::write_parquet(df, path)
  } else {
    readr::write_csv(df, path)
  }

  invisible(path)
}

# Hub submission format =========================================================
# Hubverse forecast hubs expect one file per model named
# <reference_date>-<team>-<model>.csv with the columns below, only
# horizons >= 0, and a `location` (here: the target group) and `target`.

hub_safe_name <- function(x) {
  x <- gsub("[^A-Za-z0-9]+", "_", as.character(x))
  x <- gsub("^_+|_+$", "", x)
  ifelse(nchar(x) == 0, "model", x)
}

to_hub_submission <- function(df, target, location_map = NULL) {
  target <- trimws(as.character(target %||% ""))
  if (!nzchar(target)) target <- "wk inc"
  out <- df |>
    dplyr::mutate(
      reference_date = as.Date(reference_date),
      target_end_date = as.Date(target_end_date),
      horizon = as.integer(round(as.numeric(horizon))),
      location = as.character(target_group)
    ) |>
    dplyr::filter(horizon >= 0)
  if (!is.null(location_map) && length(location_map) > 0) {
    mapped <- unname(location_map[out$location])
    out$location <- ifelse(is.na(mapped), out$location, mapped)
  }
  out |>
    dplyr::transmute(
      model = as.character(model),
      reference_date = format(reference_date, "%Y-%m-%d"),
      target = target,
      horizon,
      location,
      target_end_date = format(target_end_date, "%Y-%m-%d"),
      output_type = as.character(output_type),
      output_type_id = as.character(output_type_id),
      value = as.numeric(value)
    ) |>
    dplyr::arrange(model, location, horizon, as.numeric(output_type_id))
}

# With several datasets (a `dataset` column), each dataset's files go in a
# folder of their own, since a hub file's locations are one dataset's target
# groups.
write_hub_submission_zip <- function(df, output_zip, team, target, location_map = NULL) {
  team <- hub_safe_name(if (is.null(team) || !nzchar(trimws(team))) "MicroHub" else team)
  datasets <- dataset_values(df)
  parts <- if (length(datasets) == 0) list(list(folder = NULL, df = df)) else {
    folders <- make.unique(hub_safe_name(datasets), sep = "_")
    lapply(seq_along(datasets), function(i) list(folder = folders[[i]], df = dataset_slice(df, datasets[[i]])))
  }
  hubs <- lapply(parts, function(p) to_hub_submission(p$df, target, location_map))
  if (sum(vapply(hubs, nrow, integer(1))) == 0) stop("There are no forecasts for this week or later to submit.", call. = FALSE)
  temp_dir <- tempfile("microhub-hub-submission_")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
  files <- character()
  for (i in seq_along(parts)) {
    hub <- hubs[[i]]
    models <- unique(hub$model)
    # Configuration names that differ only in punctuation ("STArima (K: 5)",
    # "STArima K-5") must not share a folder and overwrite each other.
    safe_models <- stats::setNames(make.unique(hub_safe_name(models), sep = "_"), models)
    for (m in models) {
      model_df <- hub[hub$model == m, , drop = FALSE]
      ref <- max(model_df$reference_date)
      model_dir <- paste0(team, "-", safe_models[[m]])
      rel_dir <- if (is.null(parts[[i]]$folder)) model_dir else file.path(parts[[i]]$folder, model_dir)
      dir.create(file.path(temp_dir, rel_dir), recursive = TRUE, showWarnings = FALSE)
      f <- file.path(rel_dir, paste0(ref, "-", model_dir, ".csv"))
      readr::write_csv(dplyr::select(model_df, -model), file.path(temp_dir, f))
      files <- c(files, f)
    }
  }
  zip::zip(zipfile = output_zip, files = files, root = temp_dir, mode = "mirror")
  invisible(output_zip)
}

write_forecast_exports_by_model <- function(df, output_zip, format, reference_date_label) {
  format <- normalize_download_format(format)
  model_names <- unique(as.character(df$model))
  file_names <- download_model_file_names(model_names, reference_date_label, format)
  temp_dir <- tempfile("microhub-output-by-model_")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  paths <- file.path(temp_dir, file_names)
  for (i in seq_along(model_names)) {
    model_df <- df |>
      dplyr::filter(as.character(model) == model_names[[i]])
    write_forecast_export(model_df, paths[[i]], format)
  }

  zip::zip(zipfile = output_zip, files = file_names, root = temp_dir, mode = "mirror")
  if (!file.exists(output_zip)) {
    stop("Failed to create model forecast zip file.", call. = FALSE)
  }

  invisible(output_zip)
}

# This week's forecast, kept together for scoring at the end of the season:
# the data file used, every forecast (models and combined), the model
# settings, and a note of the run's settings. `data_path` is the uploaded
# file, copied as it was; when it is missing, `data` is written instead.
write_weekly_archive_zip <- function(output_zip, label, forecasts, configs, data_path = NULL, data = NULL,
                                     settings = character()) {
  temp_dir <- tempfile("microhub-week_")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
  files <- c(data = paste0("data_", label, ".csv"), forecasts = paste0("forecasts_", label, ".csv"),
             settings = paste0("model-settings_", label, ".json"), about = "about-this-forecast.txt")
  if (!is.null(data_path) && file.exists(data_path)) {
    file.copy(data_path, file.path(temp_dir, files[["data"]]))
  } else {
    readr::write_csv(data, file.path(temp_dir, files[["data"]]))
  }
  readr::write_csv(forecasts, file.path(temp_dir, files[["forecasts"]]))
  writeLines(model_configs_to_json(configs), file.path(temp_dir, files[["settings"]]))
  writeLines(c(paste("MicroHub", MICROHUB_VERSION, "forecast for the week ending", label),
               paste("Saved", format(Sys.time(), "%Y-%m-%d %H:%M")), "", settings, "",
               "Keep one of these files each week. At the end of the season, the forecasts can be scored",
               "against the final data: the only true test of how they did in real time."),
             file.path(temp_dir, files[["about"]]))
  zip::zip(zipfile = output_zip, files = unname(files), root = temp_dir, mode = "mirror")
  if (!file.exists(output_zip)) stop("Failed to create this week's forecast zip file.", call. = FALSE)
  invisible(output_zip)
}

observe({
  toggleState("download_weekly_archive",
              condition = isTRUE(forecasts_current()) && length(model_results_in_order()) > 0)
})

output$download_weekly_archive <- downloadHandler(
  filename = function() paste0("microhub-week_", get_reference_date_label(combined_results()), ".zip"),
  content = function(file) {
    forecasts <- combined_results()
    label <- get_reference_date_label(forecasts)
    country <- input$country_select
    settings <- c(
      paste("Data file:", rv$upload_name %||% "unknown"),
      paste("Forecast date:", format(as.Date(input$forecast_date))),
      paste("Weeks ahead:", input$forecast_horizon),
      paste("Recent weeks excluded as incomplete:", input$data_to_drop %||% 0),
      if (length(country) > 0) paste("Country:", paste(country, collapse = ", ")),
      if (length(rv$ensemble_members) > 0) paste0("Combined forecast (", rv$ensemble_method %||% "median", "): ",
                                                  paste(rv$ensemble_members, collapse = ", ")))
    write_weekly_archive_zip(file, label, forecasts, forecast_model_configs_used(),
                             data_path = rv$upload_datapath, data = rv$raw_data, settings = settings)
  }
)

# Combine all model results into one data frame
combined_results <- reactive({
  req(rv$raw_data, forecasts_current())

  combined <- bind_rows(
    bind_rows(model_results_in_order()),
    if (length(rv$outside_models) > 0) bind_rows(rv$outside_models) else NULL,
    rv$ensemble
  )

  req(nrow(combined) > 0)

  combined |>
    mutate(
      model           = factor(model),
      reference_date  = format(reference_date, "%Y-%m-%d"),
      horizon         = round(horizon, 0),
      target_end_date = format(target_end_date, "%Y-%m-%d")

    )
})

available_download_models <- reactive({
  req(nrow(combined_results()) > 0)
  combined_results() |>
    distinct(model) |>
    pull(model) |>
    as.character()
})

# Keep intentional exclusions when a model is rerun. Only genuinely new models are added.
download_models_seen <- NULL
observe({
  choices <- available_download_models()
  current_selection <- isolate(input$download_models)

  if (is.null(download_models_seen)) {
    selected <- choices
  } else {
    selected <- intersect(current_selection, choices)
    newly_available <- setdiff(choices, download_models_seen)
    selected <- c(selected, newly_available)
  }

  download_models_seen <<- choices
  updateSelectizeInput(
    session,
    "download_models",
    choices = model_display_choices(choices),
    selected = selected,
    server = TRUE
  )
})

selected_download_results <- reactive({
  req(nrow(combined_results()) > 0)
  req(length(input$download_models) > 0)

  combined_results() |>
    filter(as.character(model) %in% input$download_models)
})

available_model_plot_results <- reactive({
  if (!forecasts_current()) return(list())
  plot_results <- lapply(model_results_in_order(), function(forecast_df) {
    name <- if (NROW(forecast_df) > 0) as.character(forecast_df$model[[1]]) else ""
    list(name = name, forecast_df = forecast_df, title = name)
  })
  plot_results <- c(unname(plot_results), list(list(
    name = "Ensemble",
    forecast_df = rv$ensemble,
    title = display_model_name("Ensemble")
  )))

  keep(plot_results, ~ has_forecast_rows(.x$forecast_df))
})

# One page per model (and dataset), with at most MAX_GROUPS_PER_PLOT target
# groups on a page: a model with more groups continues over several pages.
build_download_plot_specs <- function(plot_results) {
  unlist(lapply(plot_results, function(plot_result) {
    datasets <- dataset_values(plot_result$forecast_df)
    if (length(datasets) == 0) datasets <- list(NULL)
    unlist(lapply(datasets, function(dataset) {
      groups <- unique(as.character(dataset_slice(plot_result$forecast_df, dataset)$target_group))
      pages <- chunk_target_groups(sort(groups))
      lapply(seq_along(pages), function(i) {
        note <- if (length(pages) > 1) paste0("Page ", i, " of ", length(pages), ".")
        list(name = plot_result$name,
             plot = build_model_plot(plot_result$forecast_df, plot_result$title, groups = pages[[i]],
                                     dataset = dataset, note = note))
      })
    }), recursive = FALSE)
  }), recursive = FALSE)
}

# Enable download button when results are available
observe({
  if (forecasts_current() && length(input$download_models) > 0 && has_forecasts_in_memory(rv)) {
    enable("download_results")
  } else {
    disable("download_results")
  }
})

# Enable plots PDF download button when app-produced plots are available
observe({
  if (length(available_model_plot_results()) > 0) {
    enable("download_plots_pdf")
  } else {
    disable("download_plots_pdf")
  }
})

# Results preview table
output$results_preview <- renderDT({
  req(nrow(selected_download_results()) > 0)
  datatable(
    selected_download_results(),
    rownames  = FALSE,
    filter    = "top",
    selection = "none",
    options   = list(columnDefs = list(list(targets = 0, width = "150px")))
  )
})

# Download forecast results
output$download_results <- downloadHandler(
  filename = function() {
    format <- normalize_download_format(input$download_format)
    reference_date_label <- get_reference_date_label(selected_download_results())

    if (identical(input$download_packaging, "hub")) {
      paste0("microhub-hub-submission_", reference_date_label, ".zip")
    } else if (identical(input$download_packaging, "individual")) {
      paste0("microhub-output-by-model_", reference_date_label, ".zip")
    } else {
      paste0(
        "microhub-output_",
        reference_date_label,
        ".",
        download_file_extension(format)
      )
    }
  },
  content = function(filename) {
    format <- normalize_download_format(input$download_format)
    results <- selected_download_results()
    reference_date_label <- get_reference_date_label(results)

    if (identical(input$download_packaging, "hub")) {
      write_hub_submission_zip(
        df = results,
        output_zip = filename,
        team = input$hub_team,
        target = input$hub_target
      )
    } else if (identical(input$download_packaging, "individual")) {
      write_forecast_exports_by_model(
        df = results,
        output_zip = filename,
        format = format,
        reference_date_label = reference_date_label
      )
    } else {
      write_forecast_export(results, filename, format)
    }
  }
)

# The model configurations behind the current forecasts, as a settings file.
observe({
  toggleState("download_model_settings_used",
              condition = isTRUE(forecasts_current()) && nrow(forecast_model_configs_used()) > 0)
})

output$download_model_settings_used <- downloadHandler(
  filename = function() {
    results <- model_results_in_order()
    label <- if (length(results) > 0) get_reference_date_label(results[[1]]) else format(Sys.Date())
    paste0("microhub-model-settings_", label, ".json")
  },
  content = function(file) {
    configs <- forecast_model_configs_used()
    req(nrow(configs) > 0)
    writeLines(model_configs_to_json(configs), file)
  }
)

# Download app-produced model plots as a multi-page PDF
output$download_plots_pdf <- downloadHandler(
  filename = function() {
    plot_results <- available_model_plot_results()
    paste0(
      "microhub-plots_",
      get_reference_date_label(plot_results[[1]]$forecast_df),
      ".pdf"
    )
  },
  content = function(filename) {
    plot_results <- available_model_plot_results()
    req(length(plot_results) > 0)

    write_model_plots_pdf(
      plot_specs = build_download_plot_specs(plot_results),
      file = filename
    )
  }
)

# The PDF report. Its controls are hidden for now (see ui/tab_download.R);
# this code is kept, and still exercised by tests/workflow-smoke.R, so it can
# be brought back. Enable the report button once an Ensemble has been generated
observe({
  if (forecasts_current() && has_forecast_rows(rv$ensemble)) {
    enable("download_report_pdf")
  } else {
    disable("download_report_pdf")
  }
})

# Download the full ensemble forecast report (PDF)
output$download_report_pdf <- downloadHandler(
  filename = function() {
    paste0("microhub-report_", get_reference_date_label(rv$ensemble), "_",
           input$report_language %||% "en", ".pdf")
  },
  content = function(filename) {
    req(forecasts_current(), has_forecast_rows(rv$ensemble), rv$raw_data)
    lang <- input$report_language %||% "en"
    tryCatch({
      # One report per dataset (its own country, zone and data type), in one
      # PDF; datasets without a combined forecast are left out.
      runs <- Filter(function(run) has_forecast_rows(dataset_slice(rv$ensemble, run$name)), forecast_runs())
      reports <- lapply(runs, function(run) build_forecast_report(
        country         = if (is.null(run$name)) run$country else paste0(run$name, " (", run$country, ")"),
        raw_data        = run$data,
        ensemble        = dataset_slice(rv$ensemble, run$name),
        forecast_date   = input$forecast_date,
        data_to_drop    = input$data_to_drop,
        seasonality     = run$zone,
        # The models/method that actually produced rv$ensemble, snapshotted at
        # "Run Ensemble" time -- NOT input$ensemble_models/input$ensemble_method,
        # which reflect whatever is currently selected in the UI and may have
        # since changed without the ensemble being re-run.
        ensemble_models = rv$ensemble_members,
        ensemble_method = rv$ensemble_method,
        output_models   = setdiff(available_download_models(), "Ensemble"),
        quantiles       = rv$quantiles_needed,
        language        = lang,
        data_type       = run$data_type
      ))
      write_forecast_report_pdf(reports, filename)
    }, error = function(e) {
      # Never let a report error escape the handler: an unhandled error here can tear
      # down the Shiny session (grey "disconnected" overlay that dims the whole app
      # until restart). Write a valid one-page fallback PDF and keep the app running.
      warning("Forecast report generation failed: ", conditionMessage(e))
      write_report_error_pdf(filename, language = lang)
    })
  }
)
