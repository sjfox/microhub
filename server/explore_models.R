# Real-time forecast > 4. Explore models =======================================
#
# Each model's page (ui/tab_*.R) runs one variant at a time. The left side is
# a form of all the model's settings and an optional name; Run fits exactly
# what the form shows. The variant is looked up in the shared model list by
# its settings: settings already there rerun that configuration, new
# settings are added unticked for Generate forecast and comparisons
# (explore_variant_config(), R/model_configs.R). The right side plots
# the variant picked under "Forecast shown": every variant of the model with
# a current forecast, whether it ran here or with Generate forecast.

# Every model has a page with a form (FourCAT's is under Experimental).
explore_model_ids <- names(model_catalog())

explore_input_id <- function(model_id, what) paste0("explore_", model_id, "_", what)

# The settings a form shows when it is (re)drawn: recommended until Reset or
# "Copy these settings to the form" changes them. Bumping the version redraws
# the form.
explore_form_base <- reactiveValues()
explore_form_version <- reactiveValues()
# The variant picked under "Forecast shown": set by the picker and by Run
# (the variant just run), so the plot follows a run straight away.
explore_shown_selected <- reactiveValues()

redraw_explore_form <- function(model_id, params) {
  explore_form_base[[model_id]] <- params
  explore_form_version[[model_id]] <- (isolate(explore_form_version[[model_id]]) %||% 0) + 1
}

lapply(explore_model_ids, function(model_id) {
  specs <- model_catalog()[[model_id]]$params
  output[[paste0("explore_form_ui_", model_id)]] <- renderUI({
    explore_form_version[[model_id]]
    base <- isolate(explore_form_base[[model_id]]) %||% model_param_defaults(model_id)
    widgets <- lapply(names(specs), function(nm) {
      model_param_widget(nm, specs[[nm]], base[[nm]] %||% specs[[nm]]$default, research = TRUE,
                         id = explore_input_id(model_id, paste0("p_", nm)), help_tooltip = TRUE)
    })
    tagList(
      tags$div(class = "control-section-title", "Settings"),
      if (length(specs) == 0) tags$p(class = "plot-helper-text", "This model has no settings.") else tagList(
        widgets,
        if (identical(model_id, "inla")) tags$p(class = "plot-helper-text",
          "One curve per seasonal group, and the spatial group structures, need a file under Advanced settings below."),
        actionLink(explore_input_id(model_id, "reset"), "Reset to default", class = "small d-block mb-3"),
        textInput(explore_input_id(model_id, "name"), "Variant name (optional)", placeholder = "Named after its settings"))
    )
  })
  observeEvent(input[[explore_input_id(model_id, "reset")]], redraw_explore_form(model_id, model_param_defaults(model_id)))
  observeEvent(input[[explore_input_id(model_id, "copy")]], {
    cfg <- explore_shown_config(model_id)
    req(cfg)
    redraw_explore_form(model_id, cfg$params[[1]])
  })
})

# The settings entered in a model's form. Errors while the form is drawing.
explore_form_params <- function(model_id) {
  specs <- model_catalog()[[model_id]]$params
  values <- lapply(names(specs), function(nm) input[[explore_input_id(model_id, paste0("p_", nm))]])
  if (any(vapply(values, is.null, logical(1)))) stop("The settings are still loading. Try again.", call. = FALSE)
  stats::setNames(values, names(specs))
}

# Adds (or finds) the variant in the shared list and returns
# explore_variant_config()'s result; errors with a message for the user.
explore_add_variant <- function(model_id, params, label = "") {
  result <- explore_variant_config(model_configs(), model_id, params, label = label,
                                   reserved = names(rv$outside_models))
  model_configs(result$configs)
  if (!is.null(result$renamed_from)) {
    showNotification(paste0("These settings are already in your model list as \"", result$config$label,
                            "\", so that configuration was run under its name."), type = "message")
  }
  result
}

run_explore_variant <- function(model_id) {
  added <- tryCatch(
    explore_add_variant(model_id, explore_form_params(model_id),
                        label = input[[explore_input_id(model_id, "name")]] %||% ""),
    error = function(e) e)
  if (inherits(added, "error")) {
    showNotification(conditionMessage(added), type = "error")
    return(invisible(NULL))
  }
  config <- added$config
  ran <- tryCatch(run_model_config(config), error = function(e) {
    # A variant that never produced a forecast is not kept in the list.
    if (isTRUE(added$added)) model_configs(remove_model_config(model_configs(), config$id))
    msg <- conditionMessage(e)
    if (!nzchar(msg)) msg <- "A required setting or input was missing."
    showNotification(paste0(config$label, " failed: ", msg,
                            if (isTRUE(added$added)) " It was not added to the Models list."),
                     type = "error", duration = NULL)
    NULL
  })
  if (is.null(ran)) return(invisible(NULL))
  updateTextInput(session, explore_input_id(model_id, "name"), value = "")
  explore_shown_selected[[model_id]] <- config$id
  updateSelectInput(session, explore_input_id(model_id, "shown"), selected = config$id)
  invisible(ran)
}

lapply(names(model_catalog()), function(model_id) {
  observeEvent(input[[paste0("run_", model_id)]], run_explore_variant(model_id))
})

# Kept for scripts and tests: run Regular Baseline's configuration.
run_baseline_regular_model <- function(show_progress = TRUE) {
  run_model_config(explore_add_variant("baseline_regular", list())$config, show_progress)
}

# Forecast shown ----------------------------------------------------------------

# The model's variants with a current forecast, as select choices (id named
# by label), in model-list order.
explore_shown_choices <- function(model_id) {
  if (!isTRUE(forecasts_current())) return(character())
  configs <- model_configs()
  mine <- configs[configs$model_id == model_id, , drop = FALSE]
  has <- vapply(mine$id, function(id) has_forecast_rows(rv$model_results[[id]]), logical(1))
  stats::setNames(mine$id[has], mine$label[has])
}

# The configuration whose forecast is plotted, or NULL.
explore_shown_config <- function(model_id) {
  choices <- explore_shown_choices(model_id)
  if (length(choices) == 0) return(NULL)
  picked <- explore_shown_selected[[model_id]]
  id <- if (!is.null(picked) && picked %in% choices) picked else unname(choices[[1]])
  configs <- model_configs()
  configs[configs$id == id, , drop = FALSE]
}

lapply(names(model_catalog()), function(model_id) {
  has_settings <- length(model_catalog()[[model_id]]$params) > 0
  output[[paste0("explore_shown_ui_", model_id)]] <- renderUI({
    choices <- explore_shown_choices(model_id)
    if (length(choices) == 0) {
      stale <- has_forecasts_in_memory(rv) && !isTRUE(forecasts_current())
      return(tags$p(class = "plot-helper-text",
        if (stale) "The forecasts are out of date. Run a variant to see its forecast." else "Run a variant to see its forecast."))
    }
    current <- isolate(explore_shown_selected[[model_id]])
    selected <- if (!is.null(current) && current %in% choices) current else unname(choices[[1]])
    tagList(
      if (has_settings) selectInput(explore_input_id(model_id, "shown"), "Forecast shown", choices = choices, selected = selected),
      uiOutput(paste0("explore_shown_detail_", model_id))
    )
  })
  observeEvent(input[[explore_input_id(model_id, "shown")]], {
    explore_shown_selected[[model_id]] <- input[[explore_input_id(model_id, "shown")]]
  })
  output[[paste0("explore_shown_detail_", model_id)]] <- renderUI({
    cfg <- explore_shown_config(model_id)
    req(cfg)
    tags$p(class = "model-config-summary",
      model_config_summary(model_id, cfg$params[[1]]), tags$br(),
      if (isTRUE(cfg$forecast)) "Used in Generate forecast." else "Not used in Generate forecast.",
      if (isTRUE(cfg$compare)) " Included in comparisons." else " Not in comparisons.",
      if (has_settings) tagList(" ", actionLink(explore_input_id(model_id, "copy"), "Copy these settings to the form")))
  })
  output[[paste0(model_id, "_plots")]] <- renderPlot({
    cfg <- explore_shown_config(model_id)
    req(cfg)
    build_model_plot(rv$model_results[[cfg$id]], cfg$label)
  }, res = FORECAST_PLOT_SCREEN_RES)
  observe({
    toggleState(paste0(model_id, "_plot_download"), condition = !is.null(explore_shown_config(model_id)))
  })
  output[[paste0(model_id, "_plot_download")]] <- downloadHandler(
    filename = function() {
      cfg <- explore_shown_config(model_id)
      label <- if (is.null(cfg)) model_id else cfg$label
      paste0("plot-", gsub("[^a-z0-9]+", "_", tolower(label)), "_",
             if (is.null(cfg)) format(Sys.Date()) else get_reference_date_label(rv$model_results[[cfg$id]]), ".png")
    },
    content = function(file) {
      cfg <- explore_shown_config(model_id)
      req(cfg)
      save_model_plot_png(file, build_model_plot(rv$model_results[[cfg$id]], cfg$label))
    }
  )
})
