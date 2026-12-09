# Real-time forecast > 4. Explore models =======================================
#
# Each model's page (ui/tab_*.R) runs one variant at a time. The left side is
# a form of the model's settings, an optional name and two ticks; Run fits
# exactly what the form shows. The variant is looked up in the shared model
# list by its settings: settings already there rerun that configuration,
# new settings are added, ticked for Generate forecast or comparisons only if
# asked (explore_variant_config(), R/model_configs.R). The right side plots
# the variant picked under "Forecast shown": every variant of the model with
# a current forecast, whether it ran here or with Generate forecast.
#
# FourCAT's page (Experimental) has only a Run button and a plot; it uses
# the same run and plot code.

# Models with a settings form (every model but FourCAT).
explore_model_ids <- setdiff(names(model_catalog()), "fourcat")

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
                         id = explore_input_id(model_id, paste0("p_", nm)))
    })
    advanced <- vapply(specs, function(sp) isTRUE(sp$advanced), logical(1))
    tagList(
      if (length(specs) == 0) tags$p(class = "plot-helper-text", "This model has no settings to change.") else tagList(
        widgets[!advanced],
        if (any(advanced)) tags$details(class = "model-config-advanced", tags$summary("More settings"), widgets[advanced]),
        actionLink(explore_input_id(model_id, "reset"), "Reset to recommended settings", class = "small d-block mb-3"),
        textInput(explore_input_id(model_id, "name"), "Name (optional)",
                  placeholder = "Leave blank to name it after its settings")),
      checkboxInput(explore_input_id(model_id, "forecast"), "Also use in Generate forecast", FALSE),
      checkboxInput(explore_input_id(model_id, "compare"), "Also include in comparisons", FALSE),
      tags$p(class = "plot-helper-text",
        if (length(specs) == 0) "Run fits this model. If it is not in your model list (3. Models, on 1. Data & run) it is added; " else
          "Run fits exactly these settings. A new variant is added to your model list (3. Models, on 1. Data & run); ",
        "its forecast appears here, in Results and in Export.")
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

# Adds (or finds) the variant in the shared list and returns its
# configuration; errors with a message for the user.
explore_add_variant <- function(model_id, params, label = "", forecast = FALSE, compare = FALSE) {
  if (isTRUE(compare) && isTRUE(comparison_job$busy)) {
    showNotification("A comparison is running, so the variant is not ticked for comparisons. Tick it under 3. Models afterwards.",
                     type = "warning")
    compare <- FALSE
  }
  result <- explore_variant_config(model_configs(), model_id, params, label = label, forecast = forecast,
                                   compare = compare, reserved = names(rv$outside_models))
  model_configs(result$configs)
  if (!is.null(result$renamed_from)) {
    showNotification(paste0("These settings are already in your model list as \"", result$config$label,
                            "\", so that configuration was run under its name."), type = "message")
  }
  result$config
}

run_explore_variant <- function(model_id) {
  config <- tryCatch(
    explore_add_variant(model_id, explore_form_params(model_id),
                        label = input[[explore_input_id(model_id, "name")]] %||% "",
                        forecast = isTRUE(input[[explore_input_id(model_id, "forecast")]]),
                        compare = isTRUE(input[[explore_input_id(model_id, "compare")]])),
    error = function(e) e)
  if (inherits(config, "error")) {
    showNotification(conditionMessage(config), type = "error")
    return(invisible(NULL))
  }
  ran <- tryCatch(run_model_config(config), error = function(e) {
    if (!inherits(e, "shiny.silent.error")) {
      showNotification(paste0(config$label, " failed: ", conditionMessage(e)), type = "error", duration = NULL)
    }
    NULL
  })
  if (is.null(ran)) return(invisible(NULL))
  # A variant ticked for Generate forecast now has its forecast, so Results
  # need not say it is missing from the last Generate run.
  if (isTRUE(config$forecast) && !is.null(rv$last_generate_ids)) {
    rv$last_generate_ids <- union(rv$last_generate_ids, config$id)
  }
  explore_shown_selected[[model_id]] <- config$id
  updateSelectInput(session, explore_input_id(model_id, "shown"), selected = config$id)
  invisible(ran)
}

lapply(names(model_catalog()), function(model_id) {
  observeEvent(input[[paste0("run_", model_id)]], run_explore_variant(model_id))
})

# Kept for scripts and tests: run Regular Baseline's configuration.
run_baseline_regular_model <- function(show_progress = TRUE) {
  run_model_config(explore_add_variant("baseline_regular", list()), show_progress)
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
