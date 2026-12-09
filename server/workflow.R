# Shared run provenance. Data and run settings are compared as a signature;
# model settings live in the shared configuration table (server/
# model_configs.R), and a forecast stays current only while every stored
# result still matches a configuration with the same settings and name.
forecast_setting_ids <- c(
  "forecast_date", "data_to_drop", "excluded_seasons", "limit_growth", "forecast_output", "country_select", "seasonality",
  "forecast_horizon", "data_type"
)
current_forecast_signature <- reactive({
  list(settings = setNames(lapply(forecast_setting_ids, function(id) input[[id]]), forecast_setting_ids),
       datasets = list(countries = forecast_datasets$countries(), data_types = forecast_datasets$data_types()),
       graph = rv$neighbor_graph, seasons = rv$season_groups)
})
stored_results_match_configs <- reactive({
  results <- rv$model_results
  if (length(results) == 0) return(TRUE)
  configs <- model_configs()
  all(vapply(names(results), function(id) {
    df <- results[[id]]
    hit <- configs$label[configs$id == id]
    length(hit) == 1 && (NROW(df) == 0 || identical(as.character(df$model[[1]]), hit))
  }, logical(1)))
})
forecasts_current <- reactive({
  !is.null(rv$forecast_signature) && identical(rv$forecast_signature, current_forecast_signature()) &&
    isTRUE(stored_results_match_configs())
})

# Removing, renaming or editing a configuration changes only its own forecast:
# a removed or edited one's forecast is dropped, a renamed one's follows the
# new name, and the others stay current.
reconcile_forecasts_with_configs <- function() {
  results <- isolate(rv$model_results)
  if (length(results) == 0) return(invisible())
  fixed <- reconcile_model_results(results, isolate(model_configs()), isolate(rv$ensemble_members))
  if (length(fixed$dropped) == 0 && length(fixed$renamed) == 0) return(invisible())
  rv$model_results <- fixed$results
  if (!fixed$members_valid) {
    clear_model_run_output("ensemble", "ensemble_plots", "ensemble_plot_download")
    rv$ensemble_members <- NULL
    rv$ensemble_method <- NULL
  } else {
    rv$ensemble_members <- fixed$members
  }
  invisible()
}
observeEvent(model_configs(), reconcile_forecasts_with_configs(), ignoreInit = TRUE)

prepare_forecast_run <- function(config_id) {
  if (!isTRUE(rv$batch_running)) rv$run_all_results <- NULL
  req(isTRUE(rv$valid_data))
  reconcile_forecasts_with_configs()
  if (!isTRUE(forecasts_current())) {
    clear_default_model_suite_outputs()
    rv$outside_models <- list()
    rv$outside_model_validations <- list()
    rv$last_outside_model_validation <- NULL
  }
  # Rerunning a member of the combined forecast invalidates it even if its
  # settings match; another configuration (a variant run in Explore models)
  # leaves it as it is.
  label <- model_configs()$label[model_configs()$id == config_id]
  members <- rv$ensemble_members
  if (is.null(members) || length(label) == 0 || label %in% members) {
    clear_model_run_output("ensemble", "ensemble_plots", "ensemble_plot_download")
    rv$ensemble_members <- NULL
    rv$ensemble_method <- NULL
  }
  rv$model_results[[config_id]] <- NULL
  rv$forecast_signature <- current_forecast_signature()
}

freshness_notice <- function() {
  if (has_forecasts_in_memory(rv) && !forecasts_current()) {
    return(results_freshness_banner("settings",
      "The displayed forecasts belong to the previous setup. Generate forecasts again before downloading or combining them."))
  }
  # Still valid, but no longer what Generate forecast would run.
  ran <- rv$last_generate_ids
  if (!is.null(ran) && has_forecasts_in_memory(rv)) {
    configs <- model_configs()
    ticked <- configs$id[configs$forecast]
    added <- configs$label[configs$id %in% setdiff(ticked, ran)]
    removed <- configs$label[configs$id %in% setdiff(ran, ticked)]
    if (length(added) + length(removed) > 0) {
      return(results_freshness_banner("models",
        paste0("The forecast shown was made before you ",
          paste(c(if (length(added)) paste0("ticked ", paste(added, collapse = ", ")),
                  if (length(removed)) paste0("unticked ", paste(removed, collapse = ", "))), collapse = " and "),
          ". It is still valid for the models it contains. Generate the forecast again to use your new selection.")))
    }
  }
  NULL
}
output$forecast_freshness_ui <- renderUI(freshness_notice())

output$forecast_setup_summary_ui <- renderUI({
  if (!isTRUE(rv$valid_data)) return(helpText("Upload a CSV or try example data to get started."))
  n <- sum(model_configs()$forecast)
  n_datasets <- length(forecast_datasets$values())
  tags$p(paste(if (n_datasets > 0) paste(n_datasets, "datasets \u00b7"), length(target_groups()), "target groups \u00b7",
               input$forecast_horizon, "weeks ahead \u00b7", n, if (n == 1) "model configuration" else "model configurations"))
})
output$forecast_has_results <- reactive(has_forecasts_in_memory(rv))
outputOptions(output, "forecast_has_results", suspendWhenHidden = FALSE)
output$forecast_result_summary_ui <- renderUI({
  if (!has_forecasts_in_memory(rv)) return(div(class = "empty-state",
    h3("Your forecast will appear here"), p("Start with Data & run. Upload your data and choose Generate forecast.")))
  if (!forecasts_current()) return(NULL)
  if (!has_forecast_rows(rv$ensemble)) return(div(class = "alert alert-info",
    "Use the forecast selector below to view individual results, or continue to Export. A combined forecast needs at least two successful non-baseline models."))
  div(class = "alert alert-success", strong("Combined forecast ready. "),
      paste("Members:", paste(rv$ensemble_members, collapse = ", ")),
      tags$p(paste("Method:", rv$ensemble_method, "\u00b7 Forecast week: week ending", format(as.Date(get_reference_date_label(rv$ensemble)), "%d %b %Y"))),
      actionButton("export_forecast_results", "Continue to export", class = "btn-primary"))
})
observeEvent(input$view_forecast_results, nav_select("forecast_nav", "results", session = session))
observeEvent(input$export_forecast_results, nav_select("forecast_nav", "export", session = session))
observeEvent(input$start_forecasting, {
  nav_select("main_nav", "forecast", session = session)
  nav_select("forecast_nav", "setup", session = session)
})
observeEvent(input$load_example_data, {
  # Same replacement guard as a regular upload.
  upload <- list(name = EXAMPLE_DATA_NAME, datapath = file.path(getwd(), "data", EXAMPLE_DATA_FILE))
  if (!ask_before_replacing(rv, upload, has_forecasts_in_memory(rv), "confirm_replace_data", replace_forecasts_text)) {
    process_uploaded_data(upload)
  }
})

# Historical comparison can reuse the weekly dataset without another upload.
output$comparison_has_results <- reactive(!is.null(retrospective$result))
outputOptions(output, "comparison_has_results", suspendWhenHidden = FALSE)
output$comparison_empty_ui <- renderUI({
  if (is.null(retrospective$result) && !isTRUE(comparison_job$busy)) div(class = "empty-state", h3("Your comparison will appear here"),
    p("Start with 1. Data & setup: choose data, past forecast weeks and models, then select Compare models. Or open a saved comparison there."))
})
# A one-time copy: the Real-time forecast's data and settings are copied, and
# later changes on either page do not affect the other.
use_weekly_comparison_data <- function() {
  req(isTRUE(rv$valid_data), rv$upload_datapath)
  process_retrospective_upload(list(datapath = rv$upload_datapath, name = rv$upload_name), warn_country = FALSE)
  updateRadioButtons(session, "retrospective_data_type", selected = data_type())
  updateSelectizeInput(session, "retrospective_country_select", selected = input$country_select)
  # A file of several datasets: each dataset's country and data type.
  retrospective$pending_dataset_countries <- forecast_datasets$countries()
  retrospective$pending_dataset_types <- forecast_datasets$data_types()
  # Same reporting delay as the weekly forecast, so the comparison neither
  # trains on nor scores against weeks that are still being reported.
  updateSelectInput(session, "retrospective_data_to_drop", selected = input_or_default(input$data_to_drop, "0 weeks"))
  set_comparison_training_settings(input$excluded_seasons, isTRUE(input_or_default(input$limit_growth, TRUE)))
}
observeEvent(input$use_forecast_data, {
  if (!isTRUE(rv$valid_data)) {
    showNotification("Upload data in Real-time forecast first, or upload a dataset here.", type = "message")
    return()
  }
  if (!ask_before_replacing(retrospective, list(kind = "forecast"), !is.null(retrospective$result),
                            "confirm_retrospective_file_upload", replace_comparison_text)) {
    use_weekly_comparison_data()
  }
})

observe({
  req(forecasts_current())
  models <- as.character(unique(combined_results()$model))
  current <- isolate(input$forecast_result_model)
  selected <- if ("Ensemble" %in% models) "Ensemble" else models[[1]]
  if (!is.null(current) && current %in% models && !"Ensemble" %in% models) selected <- current
  updateSelectInput(session, "forecast_result_model", choices = model_display_choices(c(intersect("Ensemble", models), setdiff(models, "Ensemble"))), selected = selected)
})
# With several datasets, one is shown at a time (as on Test model
# performance), then one target group or all of them.
forecast_result_datasets <- reactive({
  if (!isTRUE(forecasts_current())) return(character())
  dataset_values(combined_results())
})
# Shown only with two or more datasets, like the data panel's picker; a
# single named dataset is still shown in the plot subtitle and exports.
output$forecast_result_dataset_ui <- renderUI({
  ds <- forecast_result_datasets()
  if (length(ds) < 2) return(NULL)
  current <- isolate(input$forecast_result_dataset)
  selectInput("forecast_result_dataset", "Dataset", choices = ds,
              selected = if (!is.null(current) && current %in% ds) current else ds[[1]], width = "100%")
})
forecast_result_dataset <- reactive({
  ds <- forecast_result_datasets()
  if (length(ds) == 0) return(NULL)
  if (!is.null(input$forecast_result_dataset) && input$forecast_result_dataset %in% ds) input$forecast_result_dataset else ds[[1]]
})
forecast_result_forecasts <- reactive({
  req(forecasts_current(), input$forecast_result_model)
  forecasts <- combined_results() |> dplyr::filter(as.character(model) == input$forecast_result_model)
  req(nrow(forecasts) > 0)
  forecasts
})
# One target group at a time, or all of them together when there are at most
# MAX_GROUPS_PER_PLOT (R/plot.R).
forecast_result_groups <- target_group_picker("forecast_result_group", reactive({
  if (!isTRUE(forecasts_current())) return(character())
  sort(unique(as.character(dataset_slice(combined_results(), forecast_result_dataset())$target_group)))
}))
forecast_result_plot_obj <- reactive({
  groups <- forecast_result_groups()
  build_model_plot(forecast_result_forecasts(), display_model_name(input$forecast_result_model),
                   groups = if (length(groups) > 0) groups else NULL, dataset = forecast_result_dataset())
})
output$forecast_result_plot <- renderPlot(forecast_result_plot_obj(),
  height = function() forecast_plot_height(max(1L, length(forecast_result_groups())), scale = 1.25),
  res = FORECAST_PLOT_SCREEN_RES)
# The PNG download follows whichever model is on screen (Ensemble by default).
observe({
  toggleState("ensemble_plot_download",
    condition = isTRUE(forecasts_current()) && !is.null(input$forecast_result_model) &&
      nzchar(input$forecast_result_model))
})
output$ensemble_plot_download <- downloadHandler(
  filename = function() {
    forecasts <- combined_results() |> dplyr::filter(as.character(model) == input$forecast_result_model)
    groups <- forecast_result_groups()
    model_slug <- gsub("[^a-z0-9]+", "_", tolower(input$forecast_result_model))
    if (!is.null(forecast_result_dataset())) {
      model_slug <- paste0(model_slug, "_", gsub("[^a-z0-9]+", "_", tolower(forecast_result_dataset())))
      forecasts <- dataset_slice(forecasts, forecast_result_dataset())
    }
    group_slug <- if (length(groups) == 1 && length(unique(forecasts$target_group)) > 1)
      paste0("_", gsub("[^a-z0-9]+", "_", tolower(groups))) else ""
    paste0("plot-", model_slug, group_slug, "_", get_reference_date_label(forecasts), ".png")
  },
  content = function(file) save_model_plot_png(file, forecast_result_plot_obj())
)

# Seasons that can be left out of training: every season in the data up to
# the forecast date except the current one (R/data_utils.R).
# With several datasets the seasons are named under the first dataset's
# zone; each dataset leaves them out under its own (fcast_data_for()).
removable_training_seasons <- reactive({
  req(rv$raw_data, input$forecast_date, input$data_to_drop, input$seasonality)
  available <- get_fcast_data(rv$raw_data, input$forecast_date, input$data_to_drop)
  req(nrow(available) > 0)
  seasons <- list_data_seasons(available$date, forecast_runs()[[1]]$zone)
  seasons[!seasons$current, , drop = FALSE]
})

# Season choices for "Seasons to leave out of training" (Real-time forecast
# and Test model performance each have their own).
season_choice_names <- function(seasons) {
  as.list(paste0(seasons$label, " (", format(seasons$first_date, "%b %Y"), " \u2013 ",
                 format(seasons$last_date, "%b %Y"), ifelse(seasons$partial, ", partial data)", ")")))
}
update_season_choices <- function(input_id, seasons, selected) {
  updateCheckboxGroupInput(session, input_id,
    choiceNames = season_choice_names(seasons), choiceValues = as.list(as.character(seasons$season)),
    selected = intersect(selected, as.character(seasons$season)))
}
excluded_seasons_help <- function(n_out, comparison = FALSE) {
  tags$p(class = "plot-helper-text",
    "Leave out whole seasons whose data do not reflect normal patterns, such as the COVID-19 pandemic years. ",
    "Earlier seasons are moved up so the models still see one continuous weekly series; the latest weeks keep their real dates. ",
    if (comparison) "Past forecast weeks inside a left-out season are skipped." else "The season being forecast is always used.",
    if (n_out > 0) tags$strong(sprintf(" %d season%s left out.", n_out, if (n_out == 1) "" else "s")))
}
pick_pandemic_seasons <- function(input_id, seasons, current) {
  pick <- as.character(intersect(seasons$season, pandemic_season_years()))
  if (length(pick) == 0) {
    showNotification("Your data contain no complete pandemic seasons (2020 or 2021) that can be left out.", type = "message")
  }
  updateCheckboxGroupInput(session, input_id, selected = union(current, pick))
}

observe(update_season_choices("excluded_seasons", removable_training_seasons(), isolate(input$excluded_seasons)))
output$excluded_seasons_help_ui <- renderUI(excluded_seasons_help(length(input$excluded_seasons)))
observeEvent(input$exclude_pandemic_seasons,
  pick_pandemic_seasons("excluded_seasons", removable_training_seasons(), input$excluded_seasons))
observeEvent(input$exclude_no_seasons, {
  updateCheckboxGroupInput(session, "excluded_seasons", selected = character(0))
})

# The series as the models will see it, shown only when seasons are left out
# (also used by Test model performance, server/comparison_data.R).
training_series_card <- function(warning_id, plot_id) {
  card(
    card_header("Training series after leaving out seasons"),
    tags$p(class = "plot-helper-text",
      "Earlier seasons are moved up to close the gap. Dashed lines mark where seasons were joined; a large jump there can distort forecasts."),
    uiOutput(warning_id),
    plotOutput(plot_id, height = "300px")
  )
}
season_join_warning <- function(joins, type) {
  messages <- describe_large_season_joins(joins, type)
  if (length(messages) == 0) return(NULL)
  div(class = "alert alert-warning", role = "status", tags$ul(class = "mb-0", lapply(messages, tags$li)))
}
plot_training_series <- function(df, group) {
  req(group)
  joins <- attr(df, "season_joins")
  df <- df[as.character(df$target_group) == group, , drop = FALSE]
  p <- ggplot2::ggplot(df, ggplot2::aes(date, value)) +
    ggplot2::geom_line(colour = "#002454") +
    ggplot2::labs(x = "Model time (earlier seasons moved up)", y = "Value", title = group) +
    ggplot2::theme_minimal(base_size = 13)
  if (!is.null(joins) && nrow(joins) > 0) {
    p <- p + ggplot2::geom_vline(xintercept = unique(joins$model_date[joins$target_group == group]),
                                 linetype = "dashed", colour = "#B85C00")
  }
  p
}
# The training series of the dataset shown in the data panel.
shown_training_data <- reactive({
  runs <- forecast_runs()
  shown <- forecast_data_shown$dataset()
  run <- if (is.null(shown)) runs[[1]] else runs[[match(shown, vapply(runs, `[[`, character(1), "name"))]]
  fcast_data_for(run)
})
render_training_series("", reactive(input$excluded_seasons), shown_training_data, forecast_data_shown$data_type,
                       selected_data_target_group)

# Recent incomplete weeks ------------------------------------------------------
# A best guess at how many of the latest weeks are still being reported
# (R/forecast_checks.R estimate_incomplete_weeks()), shown under "Exclude
# recent incomplete weeks" as guidance only; the setting is never changed.
weeks_excluded_now <- function() get_weeks_to_drop(input_or_default(input$data_to_drop, "0 weeks"))
incomplete_weeks_estimate <- reactive({
  req(isTRUE(rv$valid_data), rv$raw_data, input$forecast_date)
  # Each dataset's target groups are their own series here.
  available <- fold_dataset_into_group(get_fcast_data(rv$raw_data, input$forecast_date, "0 weeks"))
  estimate_incomplete_weeks(available, as.character(unlist(forecast_data_types()))[1])
})
output$incomplete_week_hint_ui <- renderUI({
  est <- tryCatch(incomplete_weeks_estimate(), error = function(e) NULL)
  if (is.null(est)) return(NULL)
  now <- weeks_excluded_now()
  differs <- !is.na(est$weeks) && est$weeks != now
  div(class = paste("alert incomplete-week-hint", if (differs && est$weeks > now) "alert-warning" else "alert-light"),
      role = "status", style = "padding:8px 12px; font-size:.92em;",
      est$text,
      if (differs) tags$div(class = "mt-1", tags$em(sprintf("Currently excluding %d week%s.", now, if (now == 1) "" else "s"))))
})

# What the forecast will use and cover, under the forecast date.
output$forecast_weeks_ui <- renderUI({
  req(isTRUE(rv$valid_data), rv$raw_data, input$forecast_date)
  horizon <- suppressWarnings(as.integer(input$forecast_horizon))
  if (length(horizon) != 1 || is.na(horizon) || horizon < 1) horizon <- 4L
  d <- tryCatch(describe_forecast_weeks(rv$raw_data, input$forecast_date, weeks_excluded_now(), horizon),
                error = function(e) NULL)
  if (is.null(d)) return(NULL)
  tags$p(class = if (!isTRUE(d$ok)) "text-danger forecast-weeks" else if (isTRUE(d$stale)) "text-warning-emphasis forecast-weeks" else "plot-helper-text forecast-weeks",
         d$text)
})
