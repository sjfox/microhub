# Compare past performance: page state, data and running ====================

# The page's state: the shared fields (R/workflow_state.R), including its own
# data and INFLAenza files, plus its comparison.
retrospective <- new_workflow_state(
  result = NULL,
  # The settings snapshot the shown result was run with, and whether that
  # run was stopped early (adopt_comparison_result()). Shown results are out
  # of date when the snapshot differs from current_comparison_settings().
  result_settings = NULL,
  result_incomplete = FALSE,
  # Seasons to leave out, copied or restored, waiting for the season choices
  # of the new data (server/comparison_jobs.R).
  pending_excluded_seasons = NULL,
  # Global ensemble member selection (model labels), shared across every
  # retrospective group -- NOT keyed per group. "Run Ensemble" applies this
  # same set (skipping any group a given member didn't complete in) to
  # every group at once, so "the ensemble" always means the same models no
  # matter which group is being viewed. See the
  # input$run_retrospective_ensemble handler further down.
  ensemble_members = character(),
  # Global Scoring Reference (baseline model) choice, shared across every
  # retrospective group -- NOT keyed per group, same reasoning as
  # ensemble_members above. Holds the user's raw pick; a group missing that
  # model still falls back via retrospective_resolve_reference_model()'s
  # normal fallback chain, so a specific group's actually-resolved reference
  # (result$scoring_reference[[group]]) can legitimately differ from this --
  # surfaced as a caveat in the all-groups summary rather than hidden. Seeded
  # after every run/load via retrospective_initial_scoring_reference().
  scoring_reference_choice = character(),
  # The user's own optional shorthand label for the CURRENT run -- purely
  # descriptive (see retrospective_sanitize_run_name()/retrospective_run_
  # folder_stamp() in R/retrospective.R). Set from input$retrospective_run_name
  # when a fresh run starts (left untouched across an incremental "add a
  # model" run, since that's still the same run), and restored from the
  # loaded run's own saved settings by process_retrospective_load(). Shown
  # in output$retrospective_run_summary_ui.
  run_name = NULL,
  # A saved comparison waiting for "Open comparison" in the replace dialog
  # (open_saved_comparison() in server/comparison_jobs.R).
  pending_load_dir = NULL
)

disable("run_retrospective")
disable("download_retrospective_zip")

# The optional dataset column (R/data_utils.R): each dataset is compared on
# its own, with its own country and data type (dataset_settings(), shared
# with Real-time forecast in server/data_setup.R).
retrospective_group_col_name <- DATASET_COL
comparison_datasets <- dataset_settings("retrospective_", retrospective)

# Retrospective's own Data Type setting -- independent of the live Data
# tab's input$data_type, since retrospective has its own, separate file
# upload (input$retrospective_file) and shouldn't silently inherit whatever
# the live tab happens to be set to. Threaded down into every
# fit_process_*() call, format_retrospective_forecasts(),
# build_retrospective_ensemble(), and validate_data(), mirroring how
# data_type() (server/init.R) flows through the live tabs.
retrospective_data_type <- reactive({
  input_or_default(input$retrospective_data_type, "count")
})

# --- Dataset helpers ---------------------------------------------------------
# These let almost all of the rendering code below stay untouched: when a
# result has no datasets, group_scoped() and friends are no-ops.

# The uploaded data's datasets and their settings.
retrospective_upload_group_col <- comparison_datasets$col
retrospective_upload_group_values <- comparison_datasets$values
current_retrospective_group_seasonality <- comparison_datasets$zones
current_retrospective_group_data_type <- comparison_datasets$data_types

# The seasonal zone for the season choices: with datasets, the first
# dataset's (as on Real-time forecast); otherwise the page's own.
comparison_primary_zone <- reactive({
  zones <- current_retrospective_group_seasonality()
  if (!is.null(retrospective_upload_group_col()) && length(zones) > 0) return(as.character(zones[[1]]))
  input_or_default(input$retrospective_seasonality, "E")
})
# Every zone the comparison's datasets use (one without datasets).
comparison_zones <- reactive({
  zones <- current_retrospective_group_seasonality()
  if (!is.null(retrospective_upload_group_col()) && length(zones) > 0) return(unique(as.character(unlist(zones))))
  input_or_default(input$retrospective_seasonality, "E")
})

# A setting the shown comparison was made with (its snapshot, so it does not
# follow the controls after the run): `field` is "data_type" or
# "seasonality"; with datasets, `dataset` picks one (the first by default).
comparison_result_setting <- function(field, dataset = NULL, default = NULL) {
  value <- retrospective$result_settings[[field]]
  if (is.null(value)) {
    live <- if (identical(field, "data_type")) {
      if (is.null(retrospective_upload_group_col())) retrospective_data_type() else current_retrospective_group_data_type()
    } else {
      if (is.null(retrospective_upload_group_col())) input$retrospective_seasonality else current_retrospective_group_seasonality()
    }
    value <- live
  }
  if (is.list(value)) {
    if (length(value) == 0) return(default)
    value <- if (!is.null(dataset) && dataset %in% names(value)) value[[dataset]] else value[[1]]
  }
  if (length(value) == 0 || is.na(value[[1]])) default else as.character(value[[1]])
}
comparison_result_data_type <- function(dataset = NULL) comparison_result_setting("data_type", dataset, "count")
comparison_result_zone <- function(dataset = NULL) comparison_result_setting("seasonality", dataset, "E")

# Changing a data type (one, or one per dataset) checks the data again, as on
# Real-time forecast (recheck_data_type() in server/data_setup.R).
recheck_data_type(retrospective, page_data_types(comparison_datasets, retrospective_data_type),
                  group_col = comparison_datasets$col)

# Group column actually present on the *completed run's* forecasts (kept
# separate from the upload-time check above since a result can outlive
# changes to the upload).
retrospective_result_group_col <- reactive({
  result <- retrospective$result
  if (is.null(result) || is.null(result$group_col)) {
    return(NULL)
  }
  if (!result$group_col %in% names(result$forecasts)) {
    return(NULL)
  }
  result$group_col
})

retrospective_result_groups <- reactive({
  group_col <- retrospective_result_group_col()
  if (is.null(group_col)) {
    return(character())
  }
  result <- retrospective$result
  # A group that fails completely (run_retrospective_forecasts_single()
  # errored for it -- see retrospective_group_failure_result()) contributes
  # zero rows to $forecasts, so reading group values from $forecasts alone
  # would silently drop it from the Group selector and hide its failure
  # message from the UI. $failures always has at least one row for a group
  # like that, so union both.
  forecast_groups <- if (group_col %in% names(result$forecasts)) {
    as.character(result$forecasts[[group_col]])
  } else {
    character()
  }
  failure_groups <- if (group_col %in% names(result$failures)) {
    as.character(result$failures[[group_col]])
  } else {
    character()
  }
  sort(unique(c(forecast_groups, failure_groups)))
})

selected_retrospective_group <- reactive({
  groups <- retrospective_result_groups()
  if (length(groups) == 0) {
    return(NULL)
  }
  if (!is.null(input$retrospective_selected_group) && input$retrospective_selected_group %in% groups) {
    input$retrospective_selected_group
  } else {
    groups[[1]]
  }
})

# Filter a combined (group-tagged) tibble down to one group -- the
# currently selected one by default, or an explicit `group_value` (used to
# loop over every group, e.g. the global "Run Ensemble" handler below).
# Returns `tbl` unchanged when the result isn't grouped.
group_scoped <- function(tbl, group_value = selected_retrospective_group()) {
  group_col <- retrospective_result_group_col()
  if (is.null(group_col) || is.null(tbl) || !group_col %in% names(tbl)) {
    return(tbl)
  }
  if (is.null(group_value)) {
    return(tbl)
  }
  tbl |> dplyr::filter(.data[[group_col]] == group_value)
}

# Like group_scoped(), but also drops the (now-constant) group column --
# for tables/plots that shouldn't show a redundant single-valued column.
group_scoped_drop <- function(tbl) {
  scoped <- group_scoped(tbl)
  group_col <- retrospective_result_group_col()
  if (is.null(scoped) || is.null(group_col) || !group_col %in% names(scoped)) {
    return(scoped)
  }
  scoped |> dplyr::select(-dplyr::all_of(group_col))
}

# The uploaded raw data, filtered to one group (the selected one by default,
# or an explicit `group_value`) and with the group column dropped -- i.e.
# exactly what that group's slice looked like when it was forecast. Needed
# to rescore/re-ensemble a group in isolation.
group_scoped_raw_data <- function(group_value = selected_retrospective_group()) {
  data <- retrospective$raw_data
  group_col <- retrospective_upload_group_col()
  if (is.null(group_col) || is.null(data) || !group_col %in% names(data)) {
    return(data)
  }
  if (is.null(group_value)) {
    return(data)
  }
  data |>
    dplyr::filter(as.character(.data[[group_col]]) == group_value) |>
    dplyr::select(-dplyr::all_of(group_col))
}

# A quick per-group health read (all succeeded / some failures / the whole
# group's run failed) so trouble spots are visible right in the selector,
# without having to switch to every group and check its own summary.
retrospective_group_health_label <- function(result, group_col, group_value) {
  failures <- result$failures
  successes <- result$successes
  n_failures <- if (!is.null(failures) && group_col %in% names(failures)) {
    nrow(failures[as.character(failures[[group_col]]) == group_value, , drop = FALSE])
  } else {
    0L
  }
  n_successes <- if (!is.null(successes) && group_col %in% names(successes)) {
    nrow(successes[as.character(successes[[group_col]]) == group_value, , drop = FALSE])
  } else {
    0L
  }

  if (n_successes == 0 && n_failures > 0) {
    paste0("\u26d4 ", group_value, " (run failed)")
  } else if (n_failures > 0) {
    paste0("\u26a0\ufe0f ", group_value, " (", n_failures, " failure", if (n_failures != 1) "s" else "", ")")
  } else {
    paste0("\u2705 ", group_value)
  }
}

output$retrospective_group_select_ui <- renderUI({
  groups <- retrospective_result_groups()
  if (length(groups) < 1) {
    return(NULL)
  }
  result <- retrospective$result
  group_col <- retrospective_result_group_col()

  choice_labels <- vapply(groups, function(g) retrospective_group_health_label(result, group_col, g), character(1))

  selectInput(
    "retrospective_selected_group",
    label = "Dataset",
    choices = stats::setNames(groups, choice_labels),
    selected = selected_retrospective_group(),
    width = "100%"
  )
})

retrospective_has_population <- reactive({
  !is.null(retrospective$raw_data) && "population" %in% names(retrospective$raw_data)
})

# Configurations ticked for Compare (server/model_configs.R), in the
# comparison engine's format. Regular Baseline is always included: it is the
# reference every relative score is measured against.
comparison_run_configs <- reactive({
  configs <- model_configs()
  baseline <- new_model_config("baseline_regular")
  if (!any(configs$compare & configs$id == baseline$id)) {
    existing <- configs[configs$id == baseline$id, , drop = FALSE]
    configs <- configs[configs$id != baseline$id, , drop = FALSE]
    if (nrow(existing) == 1) baseline$label <- existing$label
    configs <- dplyr::bind_rows(baseline, configs)
  }
  model_configs_as_run_configs(configs, use = "compare")
})


# Out of date: see comparison_settings_snapshot() in R/retrospective.R.
# The snapshot of the current setup, in the same form as the one kept with
# the result.
current_comparison_settings <- reactive({
  grouped <- !is.null(retrospective_upload_group_col())
  comparison_settings_snapshot(
    start = input$retrospective_start_week, end = input$retrospective_end_week,
    horizon = input$retrospective_horizon,
    seasonality = if (grouped) current_retrospective_group_seasonality() else input$retrospective_seasonality,
    data_type = if (grouped) current_retrospective_group_data_type() else input$retrospective_data_type,
    safeguards = comparison_safeguards(),
    neighbor_graph = retrospective$neighbor_graph, season_groups = retrospective$season_groups)
})
# Settings changed (or the run was stopped): comparing again starts fresh.
comparison_settings_changed <- reactive({
  !is.null(retrospective$result) &&
    (isTRUE(retrospective$result_incomplete) || !identical(retrospective$result_settings, current_comparison_settings()))
})
# Only the configurations changed: comparing again fits just the new ones.
comparison_selection_changed <- reactive({
  !is.null(retrospective$result) && isTRUE(tryCatch(
    comparison_models_changed(comparison_run_configs(), retrospective$result$run_configs,
                              has_population = retrospective_has_population()),
    error = function(e) FALSE))
})
comparison_result_stale <- reactive(isTRUE(comparison_settings_changed()) || isTRUE(comparison_selection_changed()))

# The one place a comparison result is shown: from a finished run or a saved
# comparison, with the settings snapshot it was run with.
adopt_comparison_result <- function(result, settings, incomplete = FALSE) {
  retrospective$result <- result
  retrospective$result_settings <- settings
  retrospective$result_incomplete <- isTRUE(incomplete)
}

link_country_to_zone("retrospective_country_select", "retrospective_seasonality", "retrospective_zone_badge_ui")

# Loads a weekly data file the same way as Real-time forecast
# (check_weekly_upload(), adopt_weekly_upload()); a file of several datasets
# gets a data type per dataset. `country`: the country to set, when known.
process_retrospective_upload <- function(upload_info, country = NULL, warn_country = TRUE) {
  comparison_job$message <- NULL
  comparison_job$cancelled <- FALSE
  check <- check_weekly_upload(upload_info$datapath, fallback_type = isolate(retrospective_data_type()),
                               group_col = retrospective_group_col_name)
  reference_dates <- if (isTRUE(check$ok)) available_retrospective_reference_dates(check$data) else as.Date(character())
  extra <- if (isTRUE(check$ok) && length(reference_dates) == 0) "The dataset must contain at least two observed weeks."
  if (!adopt_weekly_upload(retrospective, check, upload_info, extra_errors = extra)) return(invisible(NULL))
  if (check$has_groups) {
    # Each dataset's type, seeded into its control when the controls appear.
    retrospective$pending_dataset_types <- check$group_data_type
  } else if (!identical(check$data_type, isolate(retrospective_data_type()))) {
    updateRadioButtons(session, "retrospective_data_type", selected = check$data_type)
  }

  retrospective$result <- NULL
  retrospective$result_settings <- NULL
  retrospective$result_incomplete <- FALSE
  retrospective$ensemble_members <- character()
  retrospective$scoring_reference_choice <- character()
  retrospective$run_name <- NULL
  # Files checked against the previous data's target groups no longer apply.
  clear_inla_files(retrospective)
  disable("download_retrospective_zip")
  # A new dataset is a new comparison: a name typed for the last one would
  # mislabel it.
  updateTextInput(session, "retrospective_run_name", value = "")
  # A file of several datasets chooses a country per dataset instead.
  if (!check$has_groups) set_upload_country("retrospective_country_select", upload_info$name, known = country, warn = warn_country)

  date_choices <- setNames(
    format(reference_dates, "%Y-%m-%d"),
    paste("Week ending", format(reference_dates, "%d %b %Y"))
  )

  updateSelectInput(
    session,
    "retrospective_start_week",
    choices = date_choices,
    selected = date_choices[[max(1L, length(date_choices) - 25L)]]
  )
  updateSelectInput(
    session,
    "retrospective_end_week",
    choices = date_choices,
    selected = date_choices[[length(date_choices)]]
  )
}

# Neighbor graph upload (retrospective) =======================================

retrospective_target_groups <- reactive({
  req(retrospective$raw_data)
  unique(as.character(retrospective$raw_data$target_group))
})

# Neighbor graph and seasonal groups uploads: server/inla_files.R.

# Above Test model performance's steps, like Real-time forecast's notice
# (freshness_notice() in server/workflow.R): the comparison shown no longer
# matches the setup.
output$comparison_freshness_ui <- renderUI({
  if (is.null(retrospective$result) || !isTRUE(comparison_result_stale())) return(NULL)
  if (isTRUE(comparison_settings_changed())) {
    results_freshness_banner("settings",
      "The comparison shown was run with the previous setup. Compare models again to start a fresh comparison; save this one first if you need it.")
  } else {
    results_freshness_banner("models",
      "The comparison shown is still valid for the configurations it contains. Compare models again to fit the newly ticked configurations (only those are fitted) and drop any you unticked.")
  }
})

# The training settings opening a saved comparison restores. The country is
# the one it was run for; failing that, the first in its zone. Comparisons of
# several datasets choose one per dataset, so record none.
restored_safeguards <- function(loaded) {
  sg <- loaded$result$safeguards %||% list()
  if (!is.null(loaded$group_col)) {
    sg["country"] <- list(NULL)
    return(sg)
  }
  zone <- loaded$seasonality %||% "E"
  in_zone <- epizone_data$COUNTRY[epizone_data$epi_zone == zone]
  country <- if (!is.null(sg$country) && sg$country %in% in_zone) sg$country else utils::head(in_zone, 1)
  sg["country"] <- list(if (length(country)) country else NULL)
  sg
}

process_retrospective_load <- function(source_dir) {
  retrospective$upload_errors <- NULL

  loaded <- tryCatch(
    load_retrospective_run(source_dir),
    error = function(e) e
  )
  if (inherits(loaded, "error")) {
    retrospective$upload_errors <- conditionMessage(loaded)
    return(invisible(NULL))
  }

  # Validate against the data type this comparison was saved with (see
  # retrospective_load_validation_data_type() in R/retrospective.R), never
  # whatever input$retrospective_data_type currently shows: a mismatch would
  # make validate_data()'s range check reject valid saved data and abort the
  # load before retrospective$raw_data is set.
  validation_results <- tryCatch(
    validate_data(loaded$source_data_path, data_type = retrospective_load_validation_data_type(loaded)),
    error = function(e) list(error = paste("Error:", e$message))
  )
  if (length(validation_results) > 0) {
    retrospective$upload_errors <- c(
      "The data saved with this run failed validation -- it may have been edited outside the app:",
      unlist(validation_results, recursive = TRUE)
    )
    return(invisible(NULL))
  }

  completion_path <- file.path(source_dir, "comparison_completion.csv")
  completion <- if (file.exists(completion_path)) readr::read_csv(completion_path, show_col_types = FALSE) else NULL
  was_stopped <- !is.null(completion) && any(completion$status == "stopped")
  saved_dates <- if (!is.null(completion)) as.Date(completion$reference_date) else
    sort(unique(as.Date(c(loaded$result$successes$reference_date, loaded$result$failures$reference_date))))
  data <- read_raw_data(loaded$source_data_path)
  reference_dates <- available_retrospective_reference_dates(data)
  if (length(reference_dates) == 0) {
    retrospective$upload_errors <- "The data saved with this run must contain at least two observed weeks."
    return(invisible(NULL))
  }

  load_setup_result <- tryCatch({
    # Match the saved configurations to the shared list.
    has_population <- "population" %in% names(data)
    merged_configs <- merge_comparison_configs(model_configs(), loaded$result$run_configs, has_population = has_population)
    retrospective$raw_data <- data
    retrospective$valid_data <- TRUE
    run_name <- loaded$run_name %||% ""
    retrospective$run_name <- if (length(run_name) == 1 && !is.na(run_name)) run_name else ""
    retrospective$upload_name <- if (nzchar(retrospective$run_name)) {
      paste0(retrospective$run_name, " (", basename(source_dir), ")")
    } else {
      paste0("Loaded run: ", basename(source_dir))
    }
    retrospective$upload_datapath <- loaded$source_data_path
    retrospective$upload_note <- "The data saved with this comparison."
    retrospective$upload_errors <- NULL
    retrospective$ensemble_members <- loaded$result$ensemble_models %||% character()
    # Restored so a loaded run can be re-run or extended with spatial configs
    # without the user having to find and re-upload the same graph file.
    restore_inla_file(retrospective, "season_groups", loaded$season_groups)
    restore_inla_file(retrospective, "neighbor_graph", loaded$neighbor_graph)

    date_choices <- setNames(format(reference_dates, "%Y-%m-%d"), paste("Week ending", format(reference_dates, "%d %b %Y")))
    updateSelectInput(session, "retrospective_start_week", choices = date_choices, selected = if (length(saved_dates)) format(min(saved_dates), "%Y-%m-%d") else date_choices[[1]])
    updateSelectInput(session, "retrospective_end_week", choices = date_choices, selected = if (length(saved_dates)) format(max(saved_dates), "%Y-%m-%d") else date_choices[[length(date_choices)]])
    updateNumericInput(session, "retrospective_horizon", value = loaded$horizon)
    updateRadioButtons(session, "retrospective_data_type", selected = loaded$data_type %||% "count")
    updateSelectInput(session, "retrospective_data_to_drop",
                      selected = weeks_to_drop_choice(loaded$result$safeguards$data_to_drop))
    # Restore the name into the input box too, so it carries forward if the
    # user keeps adding models to this same run (an incremental run leaves
    # retrospective$run_name untouched -- see the input$run_retrospective
    # handler -- so this is really only cosmetic, but it means the box
    # doesn't show blank right after a load that DID have a name).
    updateTextInput(session, "retrospective_run_name", value = retrospective$run_name)

    if (!is.null(loaded$group_col)) {
      # Put into each dataset's controls when they are drawn for the data set
      # above (dataset_settings() in server/data_setup.R). A comparison saves
      # each dataset's zone, so the country is one in that zone (the one the
      # dataset is named after, when it is).
      zones <- loaded$group_seasonality %||% list()
      retrospective$pending_dataset_countries <- stats::setNames(
        lapply(names(zones), function(v) country_for_zone(zones[[v]], v)), names(zones))
      retrospective$pending_dataset_types <- loaded$group_data_type
    } else {
      zone <- loaded$seasonality %||% "E"
      updateRadioButtons(session, "retrospective_seasonality", selected = zone)
      country <- restored_safeguards(loaded)$country
      if (length(country) > 0) updateSelectizeInput(session, "retrospective_country_select", selected = country)
    }

    # The saved comparison's configurations become the ones ticked for
    # Compare (added to the shared list when missing), so the comparison can
    # be extended. Forecast ticks are left alone.
    model_configs(merged_configs)
    # The snapshot of the settings restored above (comparison_settings_
    # snapshot()), so the result counts as current once they arrive.
    adopt_comparison_result(loaded$result, comparison_settings_snapshot(
      start = if (length(saved_dates)) min(saved_dates) else reference_dates[[1]],
      end = if (length(saved_dates)) max(saved_dates) else reference_dates[[length(reference_dates)]],
      horizon = loaded$horizon,
      seasonality = if (!is.null(loaded$group_col)) loaded$group_seasonality else loaded$seasonality %||% "E",
      data_type = if (!is.null(loaded$group_col)) loaded$group_data_type else loaded$data_type %||% "count",
      safeguards = restored_safeguards(loaded),
      neighbor_graph = loaded$neighbor_graph, season_groups = loaded$season_groups),
      incomplete = was_stopped)
    # Compare's training settings are set to the saved comparison's, so it can
    # be extended.
    saved_sg <- loaded$result$safeguards
    if (!is.null(saved_sg)) set_comparison_training_settings(saved_sg$excluded_seasons, saved_sg$growth_cap)
    comparison_job$cancelled <- was_stopped
    comparison_job$message <- if (was_stopped) "Opened an incomplete comparison. Completed forecasts are shown; run again for a full comparison." else "Saved comparison opened."
    retrospective$scoring_reference_choice <- retrospective_initial_scoring_reference(loaded$result)

    TRUE
  }, error = function(e) e)

  if (inherits(load_setup_result, "error")) {
    retrospective$upload_errors <- paste("Error loading this run:", conditionMessage(load_setup_result))
    return(invisible(NULL))
  }

  if (!is.null(retrospective$result$zip_path) && file.exists(retrospective$result$zip_path)) {
    enable("download_retrospective_zip")
  }
  nav_select("compare_nav", "results", session = session)
}

observeEvent(input$confirm_retrospective_load_run, {
  req(retrospective$pending_load_dir)
  chosen <- retrospective$pending_load_dir
  retrospective$pending_load_dir <- NULL
  removeModal()
  process_retrospective_load(chosen)
}, ignoreInit = TRUE)

# Download the data template (one dataset, or several in one file)
output$download_retrospective_template <- downloadHandler(
  filename = function() {
    paste0(if (identical(input$retrospective_template_choice, "groups")) "microhub-template-datasets_" else "microhub-template_",
           Sys.Date(), ".csv")
  },
  content = function(file) {
    file.copy(file.path("data", if (identical(input$retrospective_template_choice, "groups")) "microhub-template-datasets.csv" else "microhub-template.csv"), file)
  }
)

# Replacing a comparison asks first, as on Real-time forecast.
replace_comparison_text <- "This clears the comparison shown. Save it first under 3. Export if you need to keep it."
observeEvent(input$retrospective_file, {
  req(input$retrospective_file)
  upload <- list(kind = "file", name = input$retrospective_file$name, datapath = input$retrospective_file$datapath)
  if (!ask_before_replacing(retrospective, upload, !is.null(retrospective$result),
                            "confirm_retrospective_file_upload", replace_comparison_text)) {
    process_retrospective_upload(upload)
  }
})

observeEvent(input$confirm_retrospective_file_upload, {
  req(retrospective$pending_upload)
  upload <- retrospective$pending_upload
  retrospective$pending_upload <- NULL
  removeModal()
  switch(upload$kind,
    forecast = use_weekly_comparison_data(),
    example = use_comparison_example(),
    process_retrospective_upload(upload))
}, ignoreInit = TRUE)

output$retrospective_upload_status_ui <- renderUI(data_upload_status_ui(retrospective, COMPARISON_EXAMPLE_NAME, div(
  class = "alert alert-secondary",
  style = "padding:8px 12px; margin-bottom:8px;",
  tags$strong("Example data: "),
  "weekly influenza hospital admissions for Delaware, Florida, Georgia, Maryland and North Carolina, ",
  "February 2022 to July 2026 (finalized data, from the workshop exercises). ",
  "The forecast weeks are set to the 2025\u201326 season from November to the end of March (22 weeks), ",
  "and the country to the United States (Zone B, season usually September\u2013May). ",
  "With all the standard models this takes several minutes; fewer weeks or models run faster.")))



output$retrospective_run_size_ui <- renderUI({
  req(retrospective$raw_data)
  n_dates <- length(selected_retrospective_reference_dates())
  n_configs <- nrow(comparison_run_configs())
  n_groups <- max(1L, length(retrospective_upload_group_values()))
  # Comparing again after a complete comparison fits only new configurations
  # (server/comparison_jobs.R).
  result <- retrospective$result
  extending <- !is.null(result) && !isTRUE(comparison_settings_changed()) && !isTRUE(comparison_job$cancelled)
  n_reused <- 0L
  if (extending) {
    aligned <- align_run_ids_with_result(comparison_run_configs(), result$run_configs, has_population = retrospective_has_population())
    n_reused <- sum(aligned$run_id %in% result$run_configs$run_id)
  }
  n_new_configs <- n_configs - n_reused
  n_runs <- n_dates * n_new_configs * n_groups

  if (extending && n_new_configs == 0) {
    # Unticked or renamed configurations: comparing again only updates the
    # results, with no new fits.
    if (isTRUE(comparison_selection_changed())) {
      return(div(class = "alert alert-light", style = "padding:8px 12px; margin:10px 0;",
        "No new fits are needed: Compare models updates the results to drop unticked configurations and use new names."))
    }
    return(div(class = "alert alert-light", style = "padding:8px 12px; margin:10px 0;",
      "Every ticked configuration is already in this comparison. Tick more to add them, or change the forecast weeks or settings to start a new comparison."))
  }
  if (n_runs == 0) {
    return(NULL)
  }

  alert_class <- if (n_runs >= 100) {
    "alert alert-warning"
  } else {
    "alert alert-info"
  }

  group_span <- if (n_groups > 1) {
    paste0(" x ", n_groups, " dataset(s)")
  } else {
    ""
  }

  div(
    class = alert_class,
    style = "padding:8px 12px; margin:10px 0;",
    tags$strong("Planned runs: "),
    paste0(n_runs, " model-date fit(s)"),
    tags$span(
      style = "display:block; font-size:.875em;",
      paste0(n_dates, " forecast week(s) x ", n_new_configs, if (extending) " new" else "", " model configuration(s)", group_span,
             if (extending) paste0(". The ", n_reused, " configuration(s) already compared are reused.") else "")
    )
  )
})

# The forecast weeks from First to Last forecast week that will be run:
# without the weeks excluded as still incomplete (not forecast dates either)
# and those inside a season left out. `stage` = "range" or "incomplete" stops
# after that step, for the blocker messages.
comparison_forecast_dates <- function(start_week, end_week, stage = "all") {
  dates <- retrospective_reference_range(retrospective$raw_data, start_week, end_week)
  if (identical(stage, "range")) return(dates)
  kept <- retrospective_drop_incomplete_tail(retrospective$raw_data, comparison_safeguards()$data_to_drop)
  dates <- if (nrow(kept) > 0) dates[dates <= max(as.Date(kept$date))] else dates[0]
  if (identical(stage, "incomplete")) return(dates)
  drop_excluded_season_dates(dates)
}

selected_retrospective_reference_dates <- reactive({
  req(retrospective$raw_data)
  req(input$retrospective_start_week, input$retrospective_end_week)
  comparison_forecast_dates(input$retrospective_start_week, input$retrospective_end_week)
})

#' Every reason "Compare models" is currently unavailable, as user-facing
#' phrases. Empty means the run can go ahead.
#'
#' Deliberately free of req(): this is the single source of truth for the
#' button's state, and a req() here would abort the observer below before it
#' could set that state, stranding the button wherever it happened to be.
#' Missing inputs are therefore tested explicitly instead.
retrospective_run_blockers <- reactive({
  blockers <- character()

  if (!isTRUE(retrospective$valid_data) || is.null(retrospective$raw_data)) {
    blockers <- c(
      blockers,
      "no valid dataset is loaded -- upload a CSV above, or load a previous run"
    )
  } else {
    start_week <- input$retrospective_start_week
    end_week <- input$retrospective_end_week

    have_weeks <- !is.null(start_week) && !is.null(end_week) &&
      nzchar(start_week) && nzchar(end_week)

    count_dates <- function(stage) {
      if (!have_weeks) return(0L)
      length(tryCatch(comparison_forecast_dates(start_week, end_week, stage), error = function(e) character()))
    }

    if (count_dates("all") == 0) {
      blockers <- c(
        blockers,
        if (count_dates("range") == 0)
          "the range from First to Last forecast week has no weeks that can be forecast"
        else if (count_dates("incomplete") == 0)
          "every forecast week in the range is among the recent incomplete weeks excluded (2. Settings) -- choose an earlier Last forecast week"
        else "every forecast week in the range falls in a season left out of training (4. Advanced settings)"
      )
    }
  }

  if (!is_valid_weeks_ahead(input$retrospective_horizon)) {
    blockers <- c(blockers, "weeks ahead must be a whole number from 1 to 6")
  }

  # One neighbor graph serves every dataset; it must link some target groups
  # of each for a spatial configuration (R/validate_neighbor_graph.R).
  spatial <- vapply(comparison_run_configs()$params, function(p) identical(p$interaction, "besagproper"), logical(1))
  uncovered <- if (any(spatial)) datasets_without_neighbor_graph(retrospective$neighbor_graph, retrospective$raw_data, data_types = comparison_datasets$data_types()) else character()
  if (length(uncovered) > 0) blockers <- c(blockers, paste0("the neighbor graph links no target groups in dataset(s) ",
    paste(uncovered, collapse = ", "), " -- upload one that does, or untick the spatial INFLAenza configuration"))

  # Regular Baseline is always added as the reference, so it alone is not a
  # comparison.
  configs <- model_configs()
  n_configs <- sum(configs$compare & configs$id != new_model_config("baseline_regular")$id)
  if (n_configs == 0) {
    blockers <- c(
      blockers,
      paste0(
        "no model configurations besides Regular Baseline (always the reference) are ticked for Compare -- tick one under 3. Models"
      )
    )
  }

  blockers
})

observe({
  toggleState(
    "run_retrospective",
    condition = !isTRUE(comparison_job$busy) && length(retrospective_run_blockers()) == 0
  )
})

# Say why, rather than leaving a greyed-out button with no explanation.
output$retrospective_run_blockers_ui <- renderUI({
  blockers <- retrospective_run_blockers()
  if (length(blockers) == 0) {
    return(NULL)
  }

  div(
    class = "plot-helper-text",
    style = "margin-top:6px;",
    tags$strong("Can't run yet: "),
    paste0(paste(blockers, collapse = "; "), ".")
  )
})

observeEvent(input$run_retrospective, {
  req(retrospective$raw_data, isTRUE(retrospective$valid_data))
  req(nrow(comparison_run_configs()) > 0)
  req(length(selected_retrospective_reference_dates()) > 0)
  start_comparison_job()
})
