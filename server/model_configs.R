# Shared model configurations: state and UI ===================================
#
# One table of configurations (R/model_configs.R) is shared by Generate
# forecast (Forecast tick), Compare past performance (Compare tick) and the
# Research tabs. Rows are rendered as plain HTML; ticks and row buttons report
# back through Shiny.setInputValue() (www/model-configs.js) as
# input$model_config_event, so no per-row input bindings are created.

model_configs <- reactiveVal(default_model_configs())

# While a comparison runs, configurations it is using cannot change.
comparison_locked_ids <- function() {
  if (!isTRUE(comparison_job$busy)) return(character())
  isolate(comparison_run_configs()$run_id)
}

model_config_editor <- reactiveValues(mode = NULL, id = NULL, model_id = NULL, context = "forecast", base = NULL)

# Configuration each Research picker should show after the next re-render
# (set when a configuration is added or edited from that tab; editing changes
# its id, so the picker's previous value no longer exists).
research_picker_next <- reactiveValues()

# Table ------------------------------------------------------------------------

model_config_row_button <- function(action, id, icon_name, title, disabled = FALSE) {
  tags$button(type = "button", class = "btn btn-sm btn-link model-config-action", title = title,
              `aria-label` = title, `data-config-action` = action, `data-config-id` = id,
              disabled = if (isTRUE(disabled)) NA else NULL, icon(icon_name))
}

# Short summary for table rows: what differs from the recommended settings.
model_config_table_summary <- function(cfg) {
  if (length(model_catalog()[[cfg$model_id]]$params) == 0) return("No settings")
  changed <- model_config_summary(cfg$model_id, cfg$params[[1]], only_changed = TRUE)
  if (!nzchar(changed)) return("Recommended settings")
  # A generated name already lists the changed settings.
  if (identical(cfg$label, model_config_auto_label(cfg$model_id, cfg$params[[1]]))) return(NULL)
  changed
}

model_config_table_ui <- function(configs, context) {
  locked <- comparison_locked_ids()
  reference_id <- new_model_config("baseline_regular")$id
  show_dev <- isTRUE(input$retrospective_research)
  rows <- lapply(seq_len(nrow(configs)), function(i) {
    cfg <- configs[i, ]
    kind <- model_catalog()[[cfg$model_id]]$kind
    if (identical(context, "compare") && identical(kind, "development") && !show_dev) return(NULL)
    is_reference <- identical(context, "compare") && identical(cfg$id, reference_id)
    ticked <- if (identical(context, "compare")) isTRUE(cfg$compare) || is_reference else isTRUE(cfg$forecast)
    tick_locked <- is_reference || (identical(context, "compare") && isTRUE(comparison_job$busy))
    row_locked <- cfg$id %in% locked
    has_params <- length(model_catalog()[[cfg$model_id]]$params) > 0
    other <- if (identical(context, "compare")) cfg$forecast else cfg$compare
    tags$tr(class = if (!ticked) "model-config-off",
      tags$td(class = "model-config-tick",
        tags$input(type = "checkbox", checked = if (ticked) NA else NULL, disabled = if (tick_locked) NA else NULL,
                   `data-config-toggle` = context, `data-config-id` = cfg$id,
                   `aria-label` = paste(if (identical(context, "compare")) "Compare" else "Forecast with", cfg$label))),
      tags$td(
        tags$div(class = "model-config-name", cfg$label,
          if (is_reference) tags$span(class = "badge text-bg-light ms-1", "reference"),
          if (identical(kind, "development")) tags$span(class = "badge text-bg-warning ms-1", "experimental")),
        tags$div(class = "model-config-summary", model_config_table_summary(cfg),
          if (!isTRUE(other) && !is_reference) tags$span(class = "model-config-other",
            if (identical(context, "compare")) " · not in forecast" else " · not in comparison"))),
      tags$td(class = "model-config-actions",
        if (has_params) model_config_row_button("edit", cfg$id, "pen", paste("Edit", cfg$label), row_locked),
        if (has_params) model_config_row_button("duplicate", cfg$id, "clone", paste("Add a variant of", cfg$label)),
        if (!identical(cfg$model_id, "baseline_regular"))
          model_config_row_button("remove", cfg$id, "trash", paste("Remove", cfg$label), row_locked))
    )
  })
  n_ticked <- if (identical(context, "compare")) nrow(comparison_run_configs()) else sum(configs$forecast)
  multi <- multi_variant_models(configs, if (identical(context, "compare")) "compare" else "forecast")
  tagList(
    tags$table(class = "table table-sm model-config-table", `data-config-context` = context,
      tags$tbody(rows)),
    if (length(multi) > 0) tags$p(class = "model-config-weight-note",
      icon("scale-unbalanced"), " ",
      paste0(paste0(names(multi), " has ", multi, " configurations ticked", collapse = "; "),
             ". By default only the first of each joins the combined forecast; choose other members under ",
             "Customize combined forecast on the Results page.")),
    tags$div(class = "model-config-footer",
      tags$button(type = "button", class = "btn btn-sm btn-outline-primary", `data-config-action` = "add",
                  `data-config-context` = context, icon("plus"), " Add model or variant"),
      tags$span(class = "plot-helper-text ms-2",
        sprintf("%d configuration%s ticked", n_ticked, if (n_ticked == 1) "" else "s")))
  )
}

output$forecast_model_configs_ui <- renderUI(model_config_table_ui(model_configs(), "forecast"))
output$compare_model_configs_ui <- renderUI(model_config_table_ui(model_configs(), "compare"))

# Editor -----------------------------------------------------------------------

# Models with settings first; a model without settings is offered only when
# it is missing (it can have just one configuration).
model_config_editor_choices <- function() {
  # Development models (FourCAT) can always be added to the weekly forecast;
  # comparisons offer them only with Research options on.
  with_dev <- !identical(model_config_editor$context, "compare") || isTRUE(input$retrospective_research)
  ids <- model_catalog_ids(if (with_dev) c("baseline", "standard", "development") else c("baseline", "standard"))
  has_params <- vapply(ids, function(id) length(model_catalog()[[id]]$params) > 0, logical(1))
  present <- isolate(model_configs())$model_id
  ids <- c(ids[has_params], ids[!has_params & !ids %in% present])
  stats::setNames(ids, vapply(ids, model_plain_label, character(1)))
}

model_param_input_id <- function(param_name) paste0("mc_p_", param_name)

model_param_widget <- function(param_name, spec, value, multi = FALSE, research = FALSE) {
  id <- model_param_input_id(param_name)
  spec <- editor_param_spec(param_name, spec, value, research)
  widget <- if (!multi) {
    retrospective_parameter_input_widget(id, utils::modifyList(spec, list(default = value)))
  } else if (identical(spec$type, "choice")) {
    checkboxGroupInput(id, spec$label, choices = spec$choices, selected = value)
  } else if (identical(spec$type, "logical")) {
    checkboxGroupInput(id, spec$label, choices = c("Off" = "FALSE", "On" = "TRUE"),
                       selected = if (isTRUE(value)) "TRUE" else "FALSE", inline = TRUE)
  } else {
    textInput(id, paste0(spec$label, " (separate values with commas)"), value = as.character(value),
              placeholder = paste0("e.g. ", spec$default, ", ", min(spec$max %||% (spec$default * 2), spec$default * 2)))
  }
  tagList(widget, if (!is.null(spec$help)) tags$p(class = "model-config-help", spec$help))
}

show_model_config_editor <- function(mode, context, id = NULL, model_id = NULL) {
  configs <- model_configs()
  cfg <- if (!is.null(id)) configs[configs$id == id, , drop = FALSE] else NULL
  if (!is.null(id) && nrow(cfg) != 1) return(invisible(NULL))
  model_config_editor$mode <- mode
  model_config_editor$id <- id
  model_config_editor$context <- context
  model_config_editor$model_id <- if (!is.null(cfg)) cfg$model_id else NULL
  model_config_editor$base <- if (!is.null(cfg)) cfg$params[[1]] else NULL
  title <- switch(mode, edit = paste("Edit", cfg$label), duplicate = paste("Add a variant of", model_plain_label(cfg$model_id)),
                  "Add a model configuration")
  showModal(modalDialog(
    title = title, size = "l", easyClose = FALSE,
    if (identical(mode, "add")) selectInput("mc_model", "Model", choices = model_config_editor_choices(),
                                            selected = model_id),
    uiOutput("mc_model_description_ui"),
    if (!identical(mode, "edit")) checkboxInput("mc_multi", "Test several values (adds one configuration per combination)", FALSE),
    uiOutput("mc_params_ui"),
    textInput("mc_label", "Name (optional)", value = if (identical(mode, "edit")) cfg$label else "",
              placeholder = "Leave blank to name it after its settings"),
    uiOutput("mc_preview_ui"),
    if (!identical(mode, "edit")) tags$p(class = "plot-helper-text", switch(context,
      forecast = "New configurations are ticked for Generate forecast and for Compare past performance.",
      "New configurations are ticked for Compare past performance only. Tick them under Models on the Forecast page to use them in your weekly forecast.")),
    footer = tagList(modalButton("Cancel"),
                     actionButton("mc_save", if (identical(mode, "edit")) "Save changes" else "Add", class = "btn-primary"))
  ))
}

editor_model_id <- reactive({
  model_config_editor$model_id %||% input$mc_model
})

# "Test several values" applies only when adding; an edit is always one
# configuration (the checkbox's last value can outlive its dialog).
editor_multi <- reactive({
  !identical(model_config_editor$mode, "edit") && isTRUE(input$mc_multi)
})

output$mc_model_description_ui <- renderUI({
  model_id <- editor_model_id()
  req(model_id)
  tags$p(class = "plot-helper-text", model_catalog()[[model_id]]$description)
})

output$mc_params_ui <- renderUI({
  model_id <- editor_model_id()
  req(model_id)
  specs <- model_catalog()[[model_id]]$params
  if (length(specs) == 0) return(tags$p(class = "plot-helper-text", "This model has no settings to change."))
  multi <- editor_multi()
  base <- isolate(model_config_editor$base) %||% model_param_defaults(model_id)
  research <- identical(isolate(model_config_editor$context), "research")
  widgets <- lapply(names(specs), function(nm) model_param_widget(nm, specs[[nm]], base[[nm]] %||% specs[[nm]]$default, multi, research))
  advanced <- vapply(specs, function(sp) isTRUE(sp$advanced), logical(1))
  tagList(
    widgets[!advanced],
    if (any(advanced)) tags$details(class = "model-config-advanced", open = if (multi) NA else NULL,
                                    tags$summary("More settings"), widgets[advanced])
  )
})

# Settings currently entered in the editor: list(values = named list of
# vectors, multi = TRUE/FALSE). NULL until the widgets exist.
editor_values <- reactive({
  model_id <- editor_model_id()
  req(model_id)
  specs <- model_catalog()[[model_id]]$params
  multi <- editor_multi()
  values <- list()
  for (nm in names(specs)) {
    raw <- input[[model_param_input_id(nm)]]
    if (is.null(raw)) return(NULL)
    spec <- specs[[nm]]
    values[[nm]] <- if (!multi) raw else if (identical(spec$type, "numeric")) parse_model_param_values(spec, raw)
                    else if (identical(spec$type, "logical")) as.logical(raw) else raw
  }
  list(values = values, multi = multi)
})

# The rows the editor would add (add/duplicate) or the edited settings.
editor_candidates <- reactive({
  model_id <- editor_model_id()
  req(model_id)
  ev <- editor_values()
  specs <- model_catalog()[[model_id]]$params
  if (length(specs) > 0 && is.null(ev)) return(NULL)
  params_list <- if (length(specs) == 0) list(list())
                 else if (isTRUE(ev$multi)) expand_model_config_grid(model_id, ev$values)
                 else list(model_config_params(model_id, ev$values))
  params_list
})

output$mc_preview_ui <- renderUI({
  candidates <- tryCatch(editor_candidates(), error = function(e) e)
  if (inherits(candidates, "error")) return(div(class = "alert alert-warning py-2", conditionMessage(candidates)))
  if (is.null(candidates)) return(NULL)
  model_id <- editor_model_id()
  configs <- model_configs()
  keys <- vapply(candidates, function(p) model_config_key(model_id, p), character(1))
  if (identical(model_config_editor$mode, "edit")) {
    clash <- setdiff(intersect(keys, configs$id), model_config_editor$id)
    if (length(clash)) return(div(class = "alert alert-warning py-2",
      paste0("These settings are the same as \"", configs$label[configs$id == clash[[1]]], "\".")))
    return(tags$p(class = "plot-helper-text", "Saving updates this configuration everywhere it is used; forecasts made with the old settings are marked out of date."))
  }
  new_keys <- setdiff(keys, configs$id)
  existing <- configs$label[configs$id %in% keys]
  labels <- vapply(candidates[keys %in% new_keys], function(p) model_config_auto_label(model_id, p), character(1))
  div(class = if (length(new_keys) == 0) "alert alert-warning py-2" else "alert alert-light py-2",
    if (length(new_keys) == 0) "These settings already exist as: " else
      sprintf("Adds %d configuration%s: ", length(new_keys), if (length(new_keys) == 1) "" else "s"),
    if (length(new_keys) == 0) paste(existing, collapse = ", ") else paste(labels, collapse = "; "),
    if (length(new_keys) > 0 && length(existing) > 0) tags$div(paste("Already present (skipped):", paste(existing, collapse = ", "))),
    if (length(new_keys) > 1) tags$div(class = "mt-1", "Each configuration is fitted separately, so runs take longer. Names are set from the settings.")
  )
})

observeEvent(input$mc_save, {
  model_id <- editor_model_id()
  req(model_id)
  result <- tryCatch({
    candidates <- editor_candidates()
    if (is.null(candidates)) stop("Settings are still loading. Try again.", call. = FALSE)
    configs <- model_configs()
    label <- trimws(input$mc_label %||% "")
    if (nzchar(label) && tolower(label) %in% tolower(names(rv$outside_models))) {
      stop("\"", label, "\" is the name of an uploaded outside model.", call. = FALSE)
    }
    if (identical(model_config_editor$mode, "edit")) {
      # An unchanged name is re-derived from the new settings when the app
      # generated it (update_model_config() keeps names the user typed).
      if (identical(label, configs$label[configs$id == model_config_editor$id])) label <- ""
      updated <- update_model_config(configs, model_config_editor$id, candidates[[1]], label)
      # Edited settings give the configuration a new id; keep the Research
      # picker on it rather than letting it fall back to another one.
      if (identical(model_config_editor$context, "research")) {
        research_picker_next[[model_id]] <- model_config_key(model_id, candidates[[1]])
      }
      list(configs = updated,
           message = "Configuration updated. Generate the forecast or run the comparison again to use it.")
    } else {
      context <- model_config_editor$context
      if (length(candidates) > 1 && nzchar(label)) label <- ""
      if (nzchar(label)) {
        problem <- model_config_label_problem(label, model_id, configs)
        if (!is.null(problem)) stop(problem, call. = FALSE)
      }
      rows <- dplyr::bind_rows(lapply(candidates, function(p) new_model_config(model_id, p, label = label,
        forecast = identical(context, "forecast"), compare = TRUE)))
      added <- add_model_configs(configs, rows)
      if (length(added$added) == 0) stop("These settings already exist as: ", paste(added$duplicates, collapse = ", "), call. = FALSE)
      if (identical(context, "research")) research_picker_next[[model_id]] <- added$added[[1]]
      list(configs = added$configs,
           message = sprintf("Added %d configuration%s%s.", length(added$added), if (length(added$added) == 1) "" else "s",
                             switch(context, forecast = ", ticked for Forecast and Compare", compare = ", ticked for Compare",
                                    research = ", ticked for Compare", "")))
    }
  }, error = function(e) e)
  if (inherits(result, "error")) {
    showNotification(conditionMessage(result), type = "error")
    return()
  }
  model_configs(result$configs)
  removeModal()
  model_config_editor$mode <- NULL
  model_config_editor$id <- NULL
  model_config_editor$model_id <- NULL
  model_config_editor$base <- NULL
  showNotification(result$message, type = "message")
})

# Row events -------------------------------------------------------------------

observeEvent(input$model_config_event, {
  ev <- input$model_config_event
  configs <- model_configs()
  id <- ev$id %||% ""
  if (id %in% comparison_locked_ids() && ev$type %in% c("edit", "remove")) {
    showNotification("This configuration is in the comparison that is running. Wait for it to finish or stop it.", type = "warning")
    return()
  }
  switch(ev$type,
    toggle = {
      field <- if (identical(ev$context, "compare")) "compare" else "forecast"
      if (identical(field, "compare") && isTRUE(comparison_job$busy)) return()
      model_configs(set_model_config_flag(configs, id, field, isTRUE(ev$value)))
    },
    add = show_model_config_editor("add", ev$context %||% "forecast"),
    "add-model" = show_model_config_editor("add", ev$context %||% "research", model_id = ev$model),
    edit = show_model_config_editor("edit", ev$context %||% "forecast", id),
    duplicate = show_model_config_editor("duplicate", ev$context %||% "forecast", id),
    remove = {
      cfg <- configs[configs$id == id, , drop = FALSE]
      if (nrow(cfg) != 1 || identical(cfg$model_id, "baseline_regular")) return()
      model_configs(remove_model_config(configs, id))
      showNotification(paste0("Removed ", cfg$label, "."), type = "message")
    }
  )
})

# Save, load, reset ------------------------------------------------------------

model_settings_download <- function() downloadHandler(
  filename = function() paste0("microhub-model-settings-", format(Sys.Date(), "%Y-%m-%d"), ".json"),
  content = function(file) writeLines(model_configs_to_json(model_configs()), file)
)
output$download_model_settings <- model_settings_download()
output$download_model_settings_compare <- model_settings_download()

# list(configs, can_add, tick_compare) waiting for the user to confirm.
pending_model_configs <- reactiveVal(NULL)

confirm_replace_model_configs <- function(new_configs, what, can_add = FALSE, tick_compare = FALSE) {
  pending_model_configs(list(configs = new_configs, can_add = can_add, tick_compare = tick_compare))
  n_now <- nrow(model_configs())
  n_new <- nrow(new_configs)
  body <- if (can_add) {
    tagList(
      tags$p(sprintf("The file has %d configuration%s.", n_new, if (n_new == 1) "" else "s"),
             if (tick_compare) " They will be ticked for Compare."),
      tags$ul(
        tags$li(tags$strong("Add to my list"), sprintf(" keeps your %d configurations and adds the file's, skipping any you already have.", n_now)),
        tags$li(tags$strong("Replace"), sprintf(" swaps your %d configurations for the file's.", n_now))),
      tags$p("The list is shared by Generate forecast and Compare past performance. Forecasts already made stay on screen but may be marked out of date."))
  } else {
    sprintf("Your %d configurations will be replaced by %d, on Generate forecast and on Compare past performance. Forecasts already made stay on screen but may be marked out of date. To keep your current list, save it first.",
            n_now, n_new)
  }
  showModal(modalDialog(title = if (can_add) paste0("Load model settings from ", what, "?") else paste0("Replace model settings with ", what, "?"),
    body,
    footer = tagList(modalButton("Cancel"),
      if (can_add) actionButton("confirm_add_model_configs", "Add to my list", class = "btn-primary"),
      actionButton("confirm_replace_model_configs", "Replace", class = if (can_add) "btn-outline-primary" else "btn-primary"))))
}

load_model_settings_file <- function(upload, tick_compare) {
  req(upload)
  loaded <- tryCatch(model_configs_from_json(paste(readLines(upload$datapath, warn = FALSE), collapse = "\n")),
                     error = function(e) e)
  if (inherits(loaded, "error")) {
    showNotification(conditionMessage(loaded), type = "error", duration = NULL)
    return()
  }
  confirm_replace_model_configs(loaded, "the saved file", can_add = TRUE, tick_compare = tick_compare)
}

observeEvent(input$upload_model_settings, load_model_settings_file(input$upload_model_settings, tick_compare = FALSE))
observeEvent(input$upload_model_settings_compare, load_model_settings_file(input$upload_model_settings_compare, tick_compare = TRUE))

observeEvent(input$reset_model_configs, confirm_replace_model_configs(default_model_configs(), "the recommended settings"))
observeEvent(input$reset_research_settings, confirm_replace_model_configs(default_model_configs(), "the recommended settings"))

apply_pending_model_configs <- function(mode) {
  pending <- pending_model_configs()
  req(pending)
  if (isTRUE(comparison_job$busy)) {
    showNotification("Wait for the comparison to finish before changing model settings.", type = "warning")
    return()
  }
  result <- apply_loaded_model_configs(model_configs(), pending$configs, mode, tick_compare = pending$tick_compare)
  model_configs(result$configs)
  pending_model_configs(NULL)
  removeModal()
  message <- if (identical(mode, "replace")) {
    sprintf("Model settings replaced (%d configurations).", nrow(result$configs))
  } else {
    paste0(sprintf("Added %d configuration%s.", length(result$added), if (length(result$added) == 1) "" else "s"),
           if (length(result$duplicates) > 0) paste0(" Already in your list: ", paste(result$duplicates, collapse = ", "), "."))
  }
  showNotification(message, type = "message")
}

observeEvent(input$confirm_replace_model_configs, apply_pending_model_configs("replace"))
observeEvent(input$confirm_add_model_configs, apply_pending_model_configs("add"))

# Research tabs ----------------------------------------------------------------

research_selected_config <- function(model_id) {
  configs <- model_configs()
  mine <- configs[configs$model_id == model_id, , drop = FALSE]
  if (nrow(mine) == 0) {
    # Models without settings (FourCAT) need no editing: create their only
    # configuration on first use.
    if (length(model_catalog()[[model_id]]$params) > 0) return(NULL)
    row <- new_model_config(model_id, forecast = FALSE, compare = FALSE)
    model_configs(dplyr::bind_rows(configs, row))
    return(row)
  }
  picked <- input[[paste0("research_config_", model_id)]]
  if (!is.null(picked) && picked %in% mine$id) return(mine[mine$id == picked, , drop = FALSE])
  if (any(mine$forecast)) return(mine[which(mine$forecast)[[1]], , drop = FALSE])
  mine[1, , drop = FALSE]
}

lapply(c("baseline_seasonal", "inla", "calcopycat", "newgbqr", "starima"), function(model_id) {
  select_id <- paste0("research_config_", model_id)
  # The picker re-renders only when the configurations change, keeping the
  # user's choice; the details below follow the choice.
  output[[paste0("research_config_ui_", model_id)]] <- renderUI({
    configs <- model_configs()
    mine <- configs[configs$model_id == model_id, , drop = FALSE]
    add_button <- tags$button(type = "button", class = "btn btn-sm btn-outline-primary", `data-config-action` = "add-model",
                              `data-config-model` = model_id, `data-config-context` = "research", icon("plus"), " Add a variant")
    if (nrow(mine) == 0) {
      return(tagList(tags$p(class = "plot-helper-text", "No configurations of this model. Add one to run it."), add_button))
    }
    current <- isolate(input[[select_id]])
    next_id <- isolate(research_picker_next[[model_id]])
    selected <- if (!is.null(next_id) && next_id %in% mine$id) next_id else
      if (!is.null(current) && current %in% mine$id) current else isolate(research_selected_config(model_id))$id
    research_picker_next[[model_id]] <- NULL
    tagList(
      selectInput(select_id, "Configuration", choices = stats::setNames(mine$id, mine$label), selected = selected),
      uiOutput(paste0("research_config_detail_", model_id)),
      tags$div(class = "d-flex gap-2 flex-wrap", uiOutput(paste0("research_config_edit_", model_id), inline = TRUE), add_button),
      tags$p(class = "plot-helper-text mt-2", "Settings are shared: changes here apply to Generate forecast and Compare past performance.")
    )
  })
  output[[paste0("research_config_detail_", model_id)]] <- renderUI({
    cfg <- research_selected_config(model_id)
    req(cfg)
    shown <- rv$research_plot_label[[model_id]]
    tags$div(
      tags$p(class = "model-config-summary", model_config_summary(model_id, cfg$params[[1]]), tags$br(),
             if (isTRUE(cfg$forecast)) "Used in Generate forecast." else "Not used in Generate forecast.",
             if (isTRUE(cfg$compare)) " Included in comparisons." else " Not in comparisons."),
      if (!is.null(shown)) tags$p(class = if (identical(shown, cfg$label)) "plot-helper-text" else "text-warning-emphasis small",
        "The plot shows: ", tags$strong(shown),
        if (!identical(shown, cfg$label)) paste0(". Select Run to see ", cfg$label, "."))
    )
  })
  output[[paste0("research_config_edit_", model_id)]] <- renderUI({
    cfg <- research_selected_config(model_id)
    req(cfg)
    tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-config-action` = "edit",
                `data-config-id` = cfg$id, `data-config-context` = "research", icon("pen"), " Edit settings")
  })
})

# Research > INFLAenza files: offer to use them ---------------------------------

inla_forecast_configs <- function() {
  configs <- model_configs()
  configs[configs$model_id == "inla" & configs$forecast, , drop = FALSE]
}

# Sets one INFLAenza setting on every INFLAenza configuration ticked for
# Forecast. Where the result duplicates another configuration, that one is
# ticked instead.
set_inla_forecast_setting <- function(param, value) {
  configs <- model_configs()
  for (id in inla_forecast_configs()$id) {
    idx <- which(configs$id == id)
    params <- configs$params[[idx]]
    params[[param]] <- value
    updated <- tryCatch(update_model_config(configs, id, params), error = function(e) e)
    if (!inherits(updated, "error")) {
      configs <- updated
      next
    }
    # Only switch the tick when the new settings match an existing
    # configuration; any other failure leaves this one ticked and unchanged,
    # so INFLAenza never silently drops out of the forecast.
    duplicate_key <- tryCatch(model_config_key("inla", params), error = function(e) NA_character_)
    if (!is.na(duplicate_key) && duplicate_key %in% configs$id) {
      configs$forecast[configs$id == duplicate_key] <- TRUE
      configs$forecast[idx] <- FALSE
    } else {
      showNotification(paste("INFLAenza settings were not changed:", conditionMessage(updated)), type = "warning")
    }
  }
  model_configs(configs)
}

output$inla_graph_action_ui <- renderUI({
  req(!is.null(rv$neighbor_graph), nrow(rv$neighbor_graph) > 0)
  todo <- inla_forecast_configs()
  todo <- todo[vapply(todo$params, function(p) !identical(p$interaction, "besagproper"), logical(1)), , drop = FALSE]
  if (nrow(todo) == 0) return(tags$p(class = "plot-helper-text", "INFLAenza is set to use the spatial structure."))
  actionButton("use_spatial_inla", "Use this graph in INFLAenza (spatial structure)", class = "btn-sm btn-outline-primary")
})
observeEvent(input$use_spatial_inla, {
  set_inla_forecast_setting("interaction", "besagproper")
  showNotification("INFLAenza now uses the spatial structure. Generate the forecast again to use it.", type = "message")
})

output$inla_season_action_ui <- renderUI({
  req(!is.null(rv$season_groups), nrow(rv$season_groups) > 0)
  todo <- inla_forecast_configs()
  todo <- todo[vapply(todo$params, function(p) !identical(p$seasonal, "season_group"), logical(1)), , drop = FALSE]
  if (nrow(todo) == 0) return(tags$p(class = "plot-helper-text", "INFLAenza is set to fit one curve per seasonal group."))
  actionButton("use_season_groups_inla", "Use these groups in INFLAenza (one curve per seasonal group)", class = "btn-sm btn-outline-primary")
})
observeEvent(input$use_season_groups_inla, {
  set_inla_forecast_setting("seasonal", "season_group")
  showNotification("INFLAenza now fits one curve per seasonal group. Generate the forecast again to use it.", type = "message")
})

# Comparison results -> forecast -------------------------------------------------

# Models compared with more than one configuration, with the best of each.
comparison_best_configs <- reactive({
  result <- retrospective$result
  req(result, result$run_configs)
  rc <- result$run_configs
  tested <- names(which(table(rc$model_id) > 1))
  best <- best_config_per_model(result$scores$overall, rc)
  best[best$model_id %in% tested & !model_is_baseline(best$model_id), , drop = FALSE]
})

comparison_n_dates <- function(result) {
  dplyr::n_distinct(c(as.character(result$forecasts$reference_date), as.character(result$failures$reference_date)))
}

output$comparison_use_best_ui <- renderUI({
  result <- retrospective$result
  best <- tryCatch(comparison_best_configs(), error = function(e) NULL)
  same <- if (!is.null(result)) identical_config_forecasts(result$forecasts, result$run_configs) else list()
  if ((is.null(best) || nrow(best) == 0) && length(same) == 0) return(NULL)
  configs <- model_configs()
  pooled <- pooled_config_scores(result$scores$overall, result$run_configs)
  metric_name <- if (nrow(pooled) > 0 && identical(pooled$metric[[1]], "mean_wis")) "WIS" else "relative WIS"
  n_dates <- comparison_n_dates(result)
  lines <- lapply(seq_len(NROW(best)), function(i) {
    b <- best[i, ]
    others <- pooled[pooled$model_id == b$model_id & pooled$run_id != b$run_id, , drop = FALSE]
    close <- nrow(others) > 0 && min(others$score) <= b$score * 1.05
    tags$li(tags$strong(paste0(model_plain_label(b$model_id), ":")), paste0(b$run_label,
      sprintf(" (%s %.3f; other versions %s)", metric_name, b$score,
              paste(sprintf("%s %.3f", others$run_label, others$score), collapse = ", "))),
      if (close) tags$em(" \u2014 within 5% of another version, so this ranking is not reliable"))
  })
  already <- NROW(best) == 0 || (all(best$run_label %in% configs$label[configs$forecast]) &&
    !any(configs$forecast & configs$model_id %in% best$model_id & !configs$label %in% best$run_label))
  div(class = "comparison-use-best",
    if (NROW(best) > 0) tagList(
      tags$p(tags$strong(paste0("Best version of each model you tested",
             if (is.finite(n_dates) && n_dates < 10) sprintf(" (over only %d forecast week%s, so treat with care)", n_dates, if (n_dates == 1) "" else "s"), ":"))),
      tags$ul(lines)),
    if (length(same) > 0) div(class = "alert alert-warning py-2",
      tags$strong("Some settings made no difference. "),
      paste0(vapply(same, function(x) paste(x, collapse = " and "), character(1)), " produced identical forecasts",
             collapse = "; "),
      ". The setting may not apply to data like yours (for example, STArima uses no seasonal pattern with under two years of data)."),
    if (NROW(best) > 0 && already) tags$p(class = "plot-helper-text", "Your weekly forecast already uses these versions.")
    else if (NROW(best) > 0) tagList(
      actionButton("use_best_configs", "Use these versions in my weekly forecast", class = "btn-outline-primary btn-sm"),
      tags$p(class = "plot-helper-text mt-1", "For each model listed, ticks the best version for Generate forecast and unticks its other versions. Every other model stays as it is."))
  )
})

observeEvent(input$use_best_configs, {
  best <- comparison_best_configs()
  req(nrow(best) > 0)
  before <- model_configs()
  model_configs(use_best_configs_for_forecast(before, best, retrospective$result$run_configs))
  msgs <- vapply(seq_len(nrow(best)), function(i) {
    was <- before$label[before$forecast & before$model_id == best$model_id[[i]]]
    was <- setdiff(was, best$run_label[[i]])
    paste0(model_plain_label(best$model_id[[i]]), ": now ", best$run_label[[i]],
           if (length(was) > 0) paste0(" instead of ", paste(was, collapse = " and ")) else "")
  }, character(1))
  showNotification(paste0(paste(msgs, collapse = "; "), ". Other models are unchanged. Generate the forecast again to apply."),
                   type = "message", duration = 12)
})

# Notes under the comparison summary: configurations that failed, what the
# combined forecast contained, and models counted more than once in it.
output$comparison_notes_ui <- renderUI({
  result <- retrospective$result
  req(result)
  scored <- as.character(unique(result$scores$overall$model))
  failed <- comparison_failure_notes(result$failures, scored, comparison_n_dates(result))
  members <- result$ensemble_models
  rc <- result$run_configs
  member_rc <- if (!is.null(rc) && length(members) > 0) rc[rc$run_label %in% members & !model_is_baseline(rc$model_id), , drop = FALSE] else NULL
  counts <- if (!is.null(member_rc)) table(member_rc$model_id) else integer()
  repeated <- counts[counts > 1]
  tagList(
    if (length(failed) > 0) div(class = "alert alert-warning py-2", role = "status",
      tags$strong("Not every configuration could be scored."), tags$ul(class = "mb-0", lapply(failed, tags$li))),
    if (length(members) > 0) tags$p(class = "plot-helper-text",
      tags$strong("Combined forecast in this comparison:"), paste0(paste(members, collapse = ", "), ".",
      if (length(repeated) > 0) paste0(" ", paste0(vapply(names(repeated), model_plain_label, ""), " is included ", repeated, " times",
                                                 collapse = "; "),
                                       ", once per version, so it weighs more than in a forecast with one version of each model."),
      " Your weekly combined forecast uses the configurations ticked on the Forecast page, which may differ."))
  )
})
