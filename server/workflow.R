# Shared run provenance: every entry point uses the visible model settings.
forecast_setting_ids <- c(
  "forecast_date", "data_to_drop", "excluded_seasons", "limit_growth", "forecast_output", "country_select", "seasonality",
  "forecast_horizon", "data_type", "forecast_uncertainty_parameter", "use_population_column",
  "inla_interaction", "inla_seasonal",
  "recent_weeks_touse_cal", "resp_week_range_cal", "calcopycat_share_groups", "calcopycat_level_matching",
  "newgbqr_model_type", "newgbqr_num_bags", "newgbqr_fit_method", "seasonal_follow_level",
  "seasonal_recalibrate", "starima_fourier_k"
)
current_forecast_signature <- reactive({
  list(settings = setNames(lapply(forecast_setting_ids, function(id) input[[id]]), forecast_setting_ids),
       graph = rv$neighbor_graph, seasons = rv$season_groups)
})
forecasts_current <- reactive({
  !is.null(rv$forecast_signature) && identical(rv$forecast_signature, current_forecast_signature())
})

prepare_forecast_run <- function(model) {
  if (!isTRUE(rv$batch_running)) rv$run_all_results <- NULL
  req(isTRUE(rv$valid_data))
  if (!isTRUE(forecasts_current())) {
    clear_default_model_suite_outputs()
    rv$outside_models <- list()
    rv$outside_model_validations <- list()
    rv$last_outside_model_validation <- NULL
  }
  # A member rerun invalidates the derived ensemble even if its settings match.
  clear_model_run_output("ensemble", "ensemble_plots", "ensemble_plot_download")
  rv$ensemble_members <- NULL
  rv$ensemble_method <- NULL
  clear_model_run_output(model, paste0(model, "_plots"), paste0(model, "_plot_download"))
  rv$forecast_signature <- current_forecast_signature()
}

freshness_notice <- function() {
  if (has_forecasts_in_memory(rv) && !forecasts_current()) {
    return(div(class = "alert alert-warning", role = "status",
      strong("Settings changed. "), "The displayed forecasts belong to the previous setup. Generate forecasts again before downloading or combining them."))
  }
  NULL
}
output$forecast_freshness_ui <- renderUI(freshness_notice())
output$research_freshness_ui <- renderUI(freshness_notice())

output$forecast_setup_summary_ui <- renderUI({
  if (!isTRUE(rv$valid_data)) return(helpText("Upload a CSV or try example data to get started."))
  tagList(tags$p(paste(length(target_groups()), "target groups \u00b7", input$forecast_horizon, "weeks ahead")),
    tags$details(tags$summary("Settings used for this forecast"),
      tags$p(paste("INFLAenza:", input$inla_interaction, "/", input$inla_seasonal,
                   "\u00b7 population adjustment:", input$use_population_column)),
      tags$p("Model settings in Research apply to both individual and combined runs.")))
})
output$forecast_has_results <- reactive(has_forecasts_in_memory(rv))
outputOptions(output, "forecast_has_results", suspendWhenHidden = FALSE)
output$forecast_result_summary_ui <- renderUI({
  if (!has_forecasts_in_memory(rv)) return(div(class = "empty-state",
    h3("Your forecast will appear here"), p("Start with Data & run. Upload your data and choose Generate forecast.")))
  if (!forecasts_current()) return(NULL)
  if (!has_forecast_rows(rv$ensemble)) return(div(class = "alert alert-info",
    "Use the forecast selector below to view individual results, or continue to Export. A combined forecast needs at least two successful non-baseline models.",
    checks_count_line()))
  div(class = "alert alert-success", strong("Combined forecast ready. "),
      paste("Members:", paste(rv$ensemble_members, collapse = ", ")),
      checks_count_line(),
      tags$p(paste("Method:", rv$ensemble_method, "\u00b7 Forecast date:", get_reference_date_label(rv$ensemble))),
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
  upload <- list(name = "Paraguay-example.csv", datapath = file.path(getwd(), "data", "microhub-template.csv"))
  if (has_forecasts_in_memory(rv)) {
    rv$pending_upload <- upload
    showModal(modalDialog(title = "Replace current data with the example?",
      "Current forecasts will be cleared. Download them first if you need to keep them.",
      footer = tagList(modalButton("Keep current data"), actionButton("confirm_replace_data", "Use example"))))
  } else {
    process_uploaded_data(upload)
  }
})

# Historical comparison can reuse the weekly dataset without another upload.
output$comparison_has_results <- reactive(!is.null(retrospective$result))
outputOptions(output, "comparison_has_results", suspendWhenHidden = FALSE)
output$comparison_empty_ui <- renderUI({
  if (is.null(retrospective$result)) div(class = "empty-state", h3("How did the models perform?"),
    p("Choose data and a range of past forecast dates, then select Compare models. Scores and forecasts will appear here."))
})
use_weekly_comparison_data <- function() {
  req(isTRUE(rv$valid_data), rv$active_upload_datapath)
  process_retrospective_upload(list(datapath = rv$active_upload_datapath, name = rv$active_upload_name))
  updateRadioButtons(session, "retrospective_data_type", selected = data_type())
  updateSelectizeInput(session, "retrospective_country_select", selected = input$country_select)
  # Same reporting delay as the weekly forecast, so the comparison neither
  # trains on nor scores against weeks that are still being reported.
  updateSelectInput(session, "retrospective_data_to_drop", selected = input_or_default(input$data_to_drop, "0 weeks"))
}
observeEvent(rv$active_upload_datapath, {
  if (is.null(retrospective$raw_data) && isTRUE(rv$valid_data)) use_weekly_comparison_data()
})
observeEvent(input$use_forecast_data, {
  if (!isTRUE(rv$valid_data)) {
    showNotification("Upload data in Forecast first, or choose another dataset below.", type = "message")
    return()
  }
  if (!is.null(retrospective$result)) {
    retrospective$pending_upload <- list(datapath = rv$active_upload_datapath, name = rv$active_upload_name)
    showModal(modalDialog(title = "Use the forecast dataset?",
      "This replaces the comparison shown here. Save it first if you need to keep it.",
      footer = tagList(modalButton("Keep comparison"), actionButton("confirm_retrospective_file_upload", "Use dataset"))))
  } else use_weekly_comparison_data()
})
observeEvent(input$retrospective_research, {
  choices <- if (isTRUE(input$retrospective_research)) retrospective_model_choices else
    retrospective_model_choices[!retrospective_model_choices %in% retrospective_development_model_choices]
  selected <- union("baseline_regular", intersect(input$retrospective_models, unname(choices)))
  updateCheckboxGroupInput(session, "retrospective_models", choices = choices, selected = selected)
  if (!isTRUE(input$retrospective_research)) {
    reset_retrospective_configs_to_defaults(selected)
    mark_retrospective_result_stale(time_period_changed = TRUE)
  }
}, ignoreInit = TRUE)

observe({
  req(forecasts_current())
  models <- as.character(unique(combined_results()$model))
  current <- isolate(input$forecast_result_model)
  selected <- if ("Ensemble" %in% models) "Ensemble" else models[[1]]
  if (!is.null(current) && current %in% models && !"Ensemble" %in% models) selected <- current
  updateSelectInput(session, "forecast_result_model", choices = c(intersect("Ensemble", models), setdiff(models, "Ensemble")), selected = selected)
})
forecast_result_plot_obj <- reactive({
  req(forecasts_current(), input$forecast_result_model)
  forecasts <- combined_results() |> dplyr::filter(as.character(model) == input$forecast_result_model)
  req(nrow(forecasts) > 0)
  build_model_plot(forecasts, paste("Forecast:", input$forecast_result_model))
})
output$forecast_result_plot <- renderPlot(forecast_result_plot_obj())
# The PNG download follows whichever model is on screen (Ensemble by default).
observe({
  toggleState("ensemble_plot_download",
    condition = isTRUE(forecasts_current()) && !is.null(input$forecast_result_model) &&
      nzchar(input$forecast_result_model))
})
output$ensemble_plot_download <- downloadHandler(
  filename = function() {
    forecasts <- combined_results() |> dplyr::filter(as.character(model) == input$forecast_result_model)
    model_slug <- gsub("[^a-z0-9]+", "_", tolower(input$forecast_result_model))
    paste0("plot-", model_slug, "_", get_reference_date_label(forecasts), ".png")
  },
  content = function(file) save_model_plot_png(file, forecast_result_plot_obj())
)

observeEvent(input$reset_research_settings, {
  numeric_defaults <- c(recent_weeks_touse_cal = 12, resp_week_range_cal = 2,
    newgbqr_num_bags = 50)
  for (id in names(numeric_defaults)) updateNumericInput(session, id, value = numeric_defaults[[id]])
  radio_defaults <- c(calcopycat_share_groups = "shared", newgbqr_model_type = "global", newgbqr_fit_method = "fast")
  for (id in names(radio_defaults)) updateRadioButtons(session, id, selected = radio_defaults[[id]])
  updateCheckboxInput(session, "calcopycat_level_matching", value = FALSE)
  updateCheckboxInput(session, "seasonal_follow_level", value = FALSE)
  updateCheckboxInput(session, "seasonal_recalibrate", value = FALSE)
  updateRadioButtons(session, "use_population_column", selected =
    if (!is.null(rv$raw_data$population) && identical(data_type(), "count")) "Yes" else "No")
  updateSelectizeInput(session, "forecast_uncertainty_parameter", selected = "default")
  updateSelectizeInput(session, "inla_interaction", selected = "exchangeable")
  updateSelectizeInput(session, "inla_seasonal", selected = "shared")
  updateSelectInput(session, "starima_fourier_k", selected = "3")
  showNotification("Model settings reset. Generate forecasts again to apply them.", type = "message")
})

# Seasons that can be left out of training: every season in the data up to
# the forecast date except the current one (R/data_utils.R).
removable_training_seasons <- reactive({
  req(rv$raw_data, input$forecast_date, input$data_to_drop, input$seasonality)
  available <- get_fcast_data(rv$raw_data, input$forecast_date, input$data_to_drop)
  req(nrow(available) > 0)
  seasons <- list_data_seasons(available$date, input$seasonality)
  seasons[!seasons$current, , drop = FALSE]
})

observe({
  seasons <- removable_training_seasons()
  labels <- paste0(seasons$label, " (", format(seasons$first_date, "%b %Y"), " \u2013 ",
                   format(seasons$last_date, "%b %Y"),
                   ifelse(seasons$partial, ", partial data)", ")"))
  current <- isolate(input$excluded_seasons)
  updateCheckboxGroupInput(session, "excluded_seasons",
    choiceNames = as.list(labels), choiceValues = as.list(as.character(seasons$season)),
    selected = intersect(current, as.character(seasons$season)))
})

output$excluded_seasons_help_ui <- renderUI({
  n_out <- length(input$excluded_seasons)
  tags$p(class = "plot-helper-text",
    "Leave out whole seasons whose data do not reflect normal patterns, such as the COVID-19 pandemic years. ",
    "Earlier seasons are moved up so the models still see one continuous weekly series; the latest weeks keep their real dates. ",
    "The season being forecast is always used.",
    if (n_out > 0) tags$strong(sprintf(" %d season%s left out.", n_out, if (n_out == 1) "" else "s")))
})

observeEvent(input$exclude_pandemic_seasons, {
  seasons <- removable_training_seasons()
  pick <- as.character(intersect(seasons$season, pandemic_season_years()))
  if (length(pick) == 0) {
    showNotification("Your data contain no complete pandemic seasons (2020 or 2021) before the current season.", type = "message")
  }
  updateCheckboxGroupInput(session, "excluded_seasons", selected = union(input$excluded_seasons, pick))
})
observeEvent(input$exclude_no_seasons, {
  updateCheckboxGroupInput(session, "excluded_seasons", selected = character(0))
})

# The series as the models will see it, shown only when seasons are left out.
output$training_series_ui <- renderUI({
  req(length(input$excluded_seasons) > 0)
  card(
    card_header("Training series after leaving out seasons"),
    tags$p(class = "plot-helper-text",
      "Earlier seasons are moved up to close the gap. Dashed lines mark where seasons were joined; a large jump there can distort forecasts."),
    plotOutput("training_series_plot", height = "300px")
  )
})
output$training_series_plot <- renderPlot({
  req(length(input$excluded_seasons) > 0)
  df <- fcast_data()
  group <- selected_data_target_group()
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
})

# Plain-language checks on the current forecasts (R/forecast_checks.R).
# Flags models for a person to look at; nothing is dropped automatically.
current_forecast_checks <- reactive({
  req(forecasts_current())
  tryCatch(forecast_warnings(combined_results(), fcast_data(), data_type()), error = function(e) NULL)
})
checks_count_line <- function() {
  checks <- tryCatch(current_forecast_checks(), error = function(e) NULL)
  if (is.null(checks) || nrow(checks) == 0) return(NULL)
  tags$p(tags$strong(sprintf("%d thing%s to check", nrow(checks), if (nrow(checks) == 1) "" else "s")),
         " — listed below.")
}
output$forecast_warnings_ui <- renderUI({
  checks <- current_forecast_checks()
  if (is.null(checks)) return(NULL)
  if (nrow(checks) == 0) {
    return(div(class = "alert alert-success", role = "status",
      icon("circle-check"), " Automatic checks found nothing unusual in these forecasts."))
  }
  n_warn <- sum(checks$level == "warning")
  card(
    card_header(sprintf("Things to check (%d)", nrow(checks))),
    tags$p(class = "plot-helper-text",
      "These automatic checks flag forecasts worth a second look before you share them. They do not change any forecast."),
    tags$ul(lapply(seq_len(nrow(checks)), function(i) {
      tags$li(
        tags$strong(if (checks$level[i] == "warning") "Check: " else "Note: "),
        tags$em(paste0(checks$target_group[i], ", ", checks$model[i], ". ")),
        checks$message[i]
      )
    })),
    # A one-click fix where there is a clear one.
    if (any(checks$check %in% "incomplete_last") && weeks_excluded_now() < 4) {
      tags$div(actionButton("fix_exclude_latest_week", "Exclude the latest week and generate again",
                            class = "btn-primary btn-sm"))
    }
  )
})

# Recent incomplete weeks ------------------------------------------------------
# Checked as soon as data are loaded, next to "Exclude recent incomplete
# weeks", so the first forecast doesn't predict a fall that is only a week
# still being reported (R/forecast_checks.R detect_incomplete_latest_week()).
weeks_excluded_now <- function() get_weeks_to_drop(input_or_default(input$data_to_drop, "0 weeks"))
weeks_to_drop_choice <- function(n) if (n <= 0) "0 weeks" else if (n == 1) "1 week" else paste(n, "week")
exclude_one_more_week <- function() {
  n <- weeks_excluded_now() + 1
  if (n > 4) {
    showNotification("Up to 4 recent weeks can be excluded.", type = "warning")
    return(FALSE)
  }
  updateSelectInput(session, "data_to_drop", selected = weeks_to_drop_choice(n))
  TRUE
}
incomplete_latest_week <- reactive({
  req(isTRUE(rv$valid_data), rv$raw_data, input$forecast_date, input$data_to_drop)
  used <- get_fcast_data(rv$raw_data, input$forecast_date, input$data_to_drop)
  detect_incomplete_latest_week(used, data_type())
})
output$incomplete_week_hint_ui <- renderUI({
  inc <- tryCatch(incomplete_latest_week(), error = function(e) NULL)
  if (is.null(inc) || nrow(inc) == 0) return(NULL)
  fmt <- function(x) if (identical(data_type(), "proportion")) format(signif(x, 2)) else format(round(x), big.mark = ",")
  main <- inc[which.max(inc$prior_mean), ]
  others <- setdiff(inc$target_group, main$target_group)
  div(class = "alert alert-warning incomplete-week-hint", role = "status",
    tags$strong("The latest week may still be incomplete. "),
    sprintf("Week ending %s: %s is %s, against an average of %s in the three weeks before.",
            format(main$last_date, "%d %b %Y"), main$target_group, fmt(main$last_value), fmt(main$prior_mean)),
    if (length(others) > 0) sprintf(" %s also fell by more than half.", paste(others, collapse = ", ")),
    if (weeks_excluded_now() < 4) tags$div(class = "mt-2",
      actionButton("exclude_latest_week", "Exclude this week", class = "btn-outline-primary btn-sm")))
})
observeEvent(input$exclude_latest_week, exclude_one_more_week())

# Results fix: exclude the week, then generate again once the new setting
# has reached the server.
observeEvent(input$fix_exclude_latest_week, {
  if (exclude_one_more_week()) rv$rerun_after_exclude <- TRUE
})
observeEvent(input$data_to_drop, {
  # While the comparison uses the forecast dataset and hasn't been run, keep
  # its reporting delay the same as the forecast's.
  if (is.null(retrospective$result) && !is.null(retrospective$upload_name) &&
      identical(retrospective$upload_name, rv$active_upload_name)) {
    updateSelectInput(session, "retrospective_data_to_drop", selected = input$data_to_drop)
  }
  if (isTRUE(rv$rerun_after_exclude)) {
    rv$rerun_after_exclude <- FALSE
    run_default_model_suite()
  }
}, ignoreInit = TRUE)

# What the forecast will use and cover, under the forecast date.
output$forecast_weeks_ui <- renderUI({
  req(isTRUE(rv$valid_data), rv$raw_data, input$forecast_date)
  horizon <- suppressWarnings(as.integer(input$forecast_horizon))
  if (length(horizon) != 1 || is.na(horizon) || horizon < 1) horizon <- 4L
  d <- tryCatch(describe_forecast_weeks(rv$raw_data, input$forecast_date, weeks_excluded_now(), horizon),
                error = function(e) NULL)
  if (is.null(d)) return(NULL)
  tags$p(class = if (isTRUE(d$ok)) "plot-helper-text forecast-weeks" else "text-danger forecast-weeks", d$text)
})
