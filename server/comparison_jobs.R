# A background process uses only a frozen request; later UI edits cannot alter it.
comparison_job <- reactiveValues(busy = FALSE, dir = NULL, message = NULL, cancelled = FALSE)
comparison_control_ids <- c("comparison_setup", "use_forecast_data", "load_comparison_example", "retrospective_file", "retrospective_archive", "retrospective_folder",
  "retrospective_template_choice", "retrospective_data_type",
  "retrospective_country_select", "retrospective_start_week", "retrospective_end_week",
  "retrospective_horizon", "retrospective_run_name", "retrospective_data_to_drop",
  "retrospective_excluded_seasons", "retrospective_limit_growth",
  "retrospective_exclude_pandemic_seasons", "retrospective_exclude_no_seasons",
  "retrospective_neighbor_graph_file", "retrospective_season_groups_file", "run_retrospective_ensemble",
  "upload_model_settings_compare", "reset_model_configs_compare")

observeEvent(input$view_comparison_results, nav_select("compare_nav", "results", session = session))

# Liveness check that never signals the worker. tools::pskill() is unsafe here:
# on Windows it always calls TerminateProcess, whatever signal is requested.
comparison_worker_alive <- function(pid) {
  if (requireNamespace("ps", quietly = TRUE)) {
    return(tryCatch(ps::ps_is_running(ps::ps_handle(pid)), error = function(e) FALSE))
  }
  if (.Platform$OS.type == "windows") {
    out <- tryCatch(suppressWarnings(system2("tasklist",
      c("/FI", shQuote(paste0("PID eq ", pid)), "/NH"), stdout = TRUE, stderr = FALSE)),
      error = function(e) character())
    return(any(grepl(paste0("\\b", pid, "\\b"), out)))
  }
  tryCatch(tools::pskill(pid, signal = 0L), error = function(e) TRUE)
}

# Compare's own training settings (its Advanced settings), independent of the
# Real-time forecast's.
comparison_safeguards <- reactive({
  list(
    growth_cap = isTRUE(input_or_default(input$retrospective_limit_growth, TRUE)),
    excluded_seasons = sort(as.integer(input$retrospective_excluded_seasons)),
    data_to_drop = get_weeks_to_drop(input_or_default(input$retrospective_data_to_drop, "0 weeks")),
    # Recorded so a reopened comparison shows the country chosen, not just
    # its zone (comparisons of several datasets choose one per dataset).
    country = if (is.null(retrospective_upload_group_col())) input$retrospective_country_select else NULL
  )
})
# Forecast dates inside a left-out season are skipped (the engine does the
# same; this keeps the date count and run gate honest).
drop_excluded_season_dates <- function(dates) {
  excluded <- comparison_safeguards()$excluded_seasons
  if (length(excluded) == 0 || length(dates) == 0) return(dates)
  # With datasets in different zones, a date is skipped only where every
  # dataset skips it.
  skipped <- Reduce(`&`, lapply(comparison_zones(), function(zone)
    retrospective_reference_season(dates, zone) %in% excluded))
  dates[!skipped]
}
# A comparison is never extended under different safeguards: they are part of
# current_comparison_settings() (server/retrospective.R).

# Seasons that can be left out of the comparison's training: every season in
# its dataset, under the comparison's seasonal pattern.
comparison_training_seasons <- reactive({
  req(retrospective$raw_data)
  list_data_seasons(retrospective$raw_data$date, comparison_primary_zone())
})
# Settings copied in (Use forecast dataset) or restored (a saved comparison)
# are applied once the season choices for the new data are filled in.
set_comparison_training_settings <- function(excluded_seasons, growth_cap) {
  retrospective$pending_excluded_seasons <- as.character(excluded_seasons %||% character())
  updateCheckboxInput(session, "retrospective_limit_growth", value = isTRUE(growth_cap))
}
# Clearing the pending value reruns the observer before the browser has sent
# the new selection back, so the value just applied is remembered for that rerun.
comparison_seasons_just_applied <- NULL
observe({
  seasons <- comparison_training_seasons()
  pending <- retrospective$pending_excluded_seasons
  selected <- pending %||% comparison_seasons_just_applied %||% isolate(input$retrospective_excluded_seasons)
  update_season_choices("retrospective_excluded_seasons", seasons, selected)
  comparison_seasons_just_applied <<- NULL
  if (!is.null(pending)) {
    comparison_seasons_just_applied <<- pending
    retrospective$pending_excluded_seasons <- NULL
  }
})
output$retrospective_excluded_seasons_help_ui <- renderUI(
  excluded_seasons_help(length(input$retrospective_excluded_seasons), comparison = TRUE))
observeEvent(input$retrospective_exclude_pandemic_seasons,
  pick_pandemic_seasons("retrospective_excluded_seasons", comparison_training_seasons(), input$retrospective_excluded_seasons))
observeEvent(input$retrospective_exclude_no_seasons, {
  retrospective$pending_excluded_seasons <- NULL
  updateCheckboxGroupInput(session, "retrospective_excluded_seasons", selected = character(0))
})

start_comparison_job <- function() {
  req(!isTRUE(comparison_job$busy))
  if (!is_valid_weeks_ahead(input$retrospective_horizon)) {
    showNotification(weeks_ahead_message, type = "error")
    return(invisible(NULL))
  }
  # After a complete comparison under the same period and settings, only new
  # configurations are fitted.
  incremental <- !is.null(retrospective$result) &&
    !isTRUE(comparison_settings_changed()) && !isTRUE(comparison_job$cancelled)
  run_name <- trimws(input_or_default(input$retrospective_run_name, ""))
  if (!nzchar(run_name)) run_name <- tools::file_path_sans_ext(retrospective$upload_name)
  # The latest excluded weeks are still being reported: never score against
  # them or forecast from them (R/retrospective.R).
  args <- list(data = retrospective_drop_incomplete_tail(retrospective$raw_data, comparison_safeguards()$data_to_drop),
    excluded_seasons = comparison_safeguards()$excluded_seasons,
    reference_dates = selected_retrospective_reference_dates(),
    horizon = input$retrospective_horizon, seasonality = input$retrospective_seasonality,
    quantiles_needed = rv$quantiles_needed, run_configs = comparison_run_configs(),
    neighbor_graph = retrospective$neighbor_graph, season_groups = retrospective$season_groups,
    group_col = retrospective_group_col_name, group_seasonality = current_retrospective_group_seasonality(),
    group_data_type = current_retrospective_group_data_type(), data_type = retrospective_data_type(),
    data_to_drop = comparison_safeguards()$data_to_drop)
  if (incremental) {
    # Configurations already in the comparison keep their stored run ids, so
    # only new ones are fitted (older saved comparisons used other ids).
    args$run_configs <- align_run_ids_with_result(args$run_configs, retrospective$result$run_configs,
                                                  has_population = retrospective_has_population())
    args$existing_result <- retrospective$result
  } else {
    args$output_dir <- file.path(microhub_data_dir("output", "retrospective"), retrospective_run_folder_stamp(run_name))
    args$auto_ensemble <- TRUE
    args$reference_model <- "Regular Baseline"
    args$run_name <- run_name
    # Saved with the comparison as uploaded, including the excluded weeks.
    args$source_data <- retrospective$raw_data
  }
  job_dir <- tempfile("microhub-comparison-")
  dir.create(job_dir)
  saveRDS(list(root = getwd(), incremental = incremental, args = args,
    growth_cap = comparison_safeguards()$growth_cap,
    safeguards = comparison_safeguards()), file.path(job_dir, "request.rds"))
  comparison_job$started <- Sys.time()
  comparison_job$dir <- job_dir
  comparison_job$incremental <- incremental
  comparison_job$run_name <- run_name
  # What the result will count as current against (adopt_comparison_result()).
  comparison_job$settings <- current_comparison_settings()
  comparison_job$cancelled <- FALSE
  comparison_job$busy <- TRUE
  comparison_job$message <- "Starting comparison. You can keep using the app while models run."
  nav_select("compare_nav", "results", session = session)
  lapply(comparison_control_ids, shinyjs::disable)
  disable("run_retrospective")
  # RHOME tells Rscript which R to run. Without it, Rscript uses the R_HOME
  # compiled in at build time, which in the relocated desktop runtime points
  # at a system R that does not exist ("Rscript execution error: No such
  # file or directory").
  Sys.setenv(RHOME = R.home())
  status <- tryCatch(system2(file.path(R.home("bin"), "Rscript"),
    args = c(shQuote(file.path(getwd(), "server", "comparison_worker.R")), shQuote(job_dir)),
    stdout = file.path(job_dir, "worker.log"), stderr = file.path(job_dir, "worker.log"), wait = FALSE), error = identity)
  if (inherits(status, "error") || !identical(as.integer(status), 0L)) {
    comparison_job$busy <- FALSE
    comparison_job$message <- "The comparison process could not start. Check that the local R runtime can launch Rscript."
    lapply(comparison_control_ids, shinyjs::enable)
  }
}

observe({
  req(isTRUE(comparison_job$busy))
  invalidateLater(1000, session)
  job_dir <- comparison_job$dir
  completed <- file.path(job_dir, "done.rds")
  if (!file.exists(completed)) {
    pid_path <- file.path(job_dir, "pid")
    pid <- if (file.exists(pid_path)) suppressWarnings(as.integer(readLines(pid_path, warn = FALSE)[1])) else NA_integer_
    alive <- if (!is.na(pid)) comparison_worker_alive(pid) else TRUE
    elapsed <- as.numeric(difftime(Sys.time(), comparison_job$started, units = "secs"))
    log_path <- file.path(job_dir, "worker.log")
    # The worker writes its pid before anything else, so output with no pid
    # means R itself failed to start: report it now rather than after 60 s.
    failed_start <- is.na(pid) && (elapsed > 60 ||
      (elapsed > 5 && file.exists(log_path) && isTRUE(file.size(log_path) > 0)))
    if (!isTRUE(alive) || failed_start) {
      comparison_job$busy <- FALSE
      log_path <- file.path(job_dir, "worker.log")
      log_tail <- if (file.exists(log_path)) tail(readLines(log_path, warn = FALSE), 3) else character()
      comparison_job$message <- paste(
        "The comparison process stopped unexpectedly. Previous results are still available; run again to retry.",
        if (length(log_tail)) paste("Details:", paste(log_tail, collapse = " ")) else "")
      lapply(comparison_control_ids, shinyjs::enable)
      return()
    }
    progress <- if (file.exists(file.path(job_dir, "progress.rds")))
      tryCatch(suppressWarnings(readRDS(file.path(job_dir, "progress.rds"))), error = function(e) NULL) else NULL
    if (!is.null(progress) && !comparison_job$cancelled) comparison_job$message <- progress
    return()
  }
  finished <- tryCatch(readRDS(completed), error = function(e) NULL)
  if (is.null(finished)) return()
  comparison_job$busy <- FALSE
  lapply(comparison_control_ids, shinyjs::enable)
  if (!is.null(finished$error)) {
    comparison_job$message <- paste("Comparison failed:", finished$error, "Previous results are still available. Adjust the setup and try again.")
    return()
  }
  # Whether the combined forecast before an extension was the automatic one
  # (Real-time forecast's rule, comparison_auto_members()), so it can be kept
  # that way.
  auto_members <- function(result) {
    comparison_auto_members(result$successes$model, result$run_configs)
  }
  previous <- retrospective$result
  was_automatic <- !is.null(previous) && {
    members <- previous$ensemble_models %||% character()
    length(members) == 0 || setequal(members, auto_members(previous))
  }
  adopt_comparison_result(finished$result, comparison_job$settings, incomplete = finished$cancelled)
  retrospective$run_name <- comparison_job$run_name
  # An extension keeps the chosen scoring reference while it is still in the
  # comparison; one that was unticked or renamed falls back as scoring did.
  choice <- retrospective$scoring_reference_choice %||% character()
  if (!comparison_job$incremental || length(choice) == 0 ||
      !all(choice %in% as.character(finished$result$successes$model))) {
    retrospective$scoring_reference_choice <- retrospective_initial_scoring_reference(finished$result)
  }
  retrospective$ensemble_members <- finished$result$ensemble_models %||% character()
  # An extension fits only the new configurations and keeps the old combined
  # forecast: rebuild it so the new non-baseline configurations join it.
  if (isTRUE(comparison_job$incremental) && was_automatic && !isTRUE(finished$cancelled)) {
    members <- auto_members(finished$result)
    if (length(members) >= 2 && !setequal(members, retrospective$ensemble_members)) {
      tryCatch(rebuild_comparison_ensemble(members, finished$result$ensemble_method %||% "median"),
        error = function(e) showNotification(paste("The combined forecast could not be rebuilt:", conditionMessage(e)), type = "warning"))
    }
  }
  comparison_job$cancelled <- isTRUE(finished$cancelled)
  comparison_job$message <- if (isTRUE(finished$cancelled))
    "Stopped. Completed forecasts have been kept and can be saved. Run again to start a complete comparison." else
    if (NROW(finished$result$failures) > 0)
      paste("Comparison finished with", NROW(finished$result$failures), "failed fit(s). Check Run summary and model status before comparing scores.") else
      "Comparison complete. Review the scores below, and save the comparison under 3. Export to reopen it later."
  if (!is.null(finished$result$zip_path) && file.exists(finished$result$zip_path)) enable("download_retrospective_zip")
  show_comparison_results()
})

# Show 2. Results, or say where the results are when the user is elsewhere.
show_comparison_results <- function() {
  nav_select("compare_nav", "results", session = session)
  if (!identical(input$main_nav, "compare")) {
    showNotification("Comparison finished. Open Test model performance to see the results.", type = "message", duration = 15)
  }
}
observeEvent(input$stop_comparison, {
  req(isTRUE(comparison_job$busy))
  file.create(file.path(comparison_job$dir, "cancel"))
  comparison_job$cancelled <- TRUE
  comparison_job$message <- "Stopping after the current model fit. Completed forecasts will be kept."
})
output$comparison_job_ui <- renderUI({
  if (is.null(comparison_job$message)) return(NULL)
  tagList(div(class = "alert alert-info", role = "status", comparison_job$message),
    if (isTRUE(comparison_job$busy) && !isTRUE(comparison_job$cancelled))
      actionButton("stop_comparison", "Stop after current fit", class = "btn-outline-secondary"))
})
session$onSessionEnded(function() {
  isolate(if (isTRUE(comparison_job$busy)) file.create(file.path(comparison_job$dir, "cancel")))
})

# Open a saved comparison, from its .zip or from that zip unzipped into a
# folder (R/comparison_archive.R).
observeEvent(input$retrospective_archive, {
  req(!isTRUE(comparison_job$busy), input$retrospective_archive)
  open_saved_comparison(tryCatch(open_comparison_archive(input$retrospective_archive$datapath), error = identity))
})
observeEvent(input$retrospective_folder, {
  req(!isTRUE(comparison_job$busy), input$retrospective_folder)
  open_saved_comparison(tryCatch(open_comparison_folder(input$retrospective_folder, isolate(input$retrospective_folder_paths)),
                                 error = identity))
})
open_saved_comparison <- function(extracted) {
  if (inherits(extracted, "error")) {
    showNotification(conditionMessage(extracted), type = "error", duration = NULL)
    return()
  }
  if (!is.null(retrospective$result)) {
    retrospective$pending_load_dir <- extracted
    showModal(modalDialog(title = "Open saved comparison?",
      "This replaces the current comparison. Save it first if you need to keep it.",
      footer = tagList(modalButton("Keep current comparison"), actionButton("confirm_retrospective_load_run", "Open comparison"))))
  } else process_retrospective_load(extracted)
}

output$comparison_safeguards_ui <- renderUI({
  sg <- comparison_safeguards()
  zone <- comparison_primary_zone()
  # One string per sentence: separate children are joined with a space.
  tags$p(class = "plot-helper-text",
    paste0("Training settings: ",
      if (length(sg$excluded_seasons) == 0) "every season used for training" else
        paste0("seasons left out of training: ", paste(season_label(sg$excluded_seasons, zone), collapse = ", "),
               " (forecast weeks inside them are skipped)"),
      "; growth limit ", if (isTRUE(sg$growth_cap)) "on." else "off."),
    if (sg$data_to_drop > 0 && !is.null(retrospective$raw_data)) {
      dates <- sort(unique(as.Date(retrospective$raw_data$date)))
      excluded <- utils::tail(dates, sg$data_to_drop)
      one <- sg$data_to_drop == 1
      paste0(" The latest ", if (one) "week" else paste(sg$data_to_drop, "weeks"),
             " of data (ending ", format(max(excluded), "%d %b %Y"), ") ", if (one) "is" else "are",
             " not scored or used as a forecast week, because ", if (one) "it" else "they",
             " may still be incomplete.")
    })
})
