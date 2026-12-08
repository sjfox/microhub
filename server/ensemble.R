# Ensemble and outside models =================================================

## Outside model upload -------------------------------------------------------

# Show template download button only once forecasts are available
output$outside_model_template_ui <- renderUI({
  req(combined_results())
  downloadButton(
    "download_outside_model_template",
    "Download Template (.csv)",
    class = "btn-sm btn-outline-secondary mb-2"
  )
})

# Generate template from first non-ensemble model's forecast structure
output$download_outside_model_template <- downloadHandler(
  filename = function() {
    paste0("outside-model-template_", Sys.Date(), ".csv")
  },
  content = function(file) {
    base_model <- combined_results() |>
      dplyr::filter(model != "Ensemble") |>
      dplyr::pull(model) |>
      as.character() |>
      unique() |>
      dplyr::first()

    template <- combined_results() |>
      dplyr::filter(model == base_model) |>
      dplyr::mutate(model = "Outside Model", value = NA_real_) |>
      dplyr::select(dplyr::any_of(DATASET_COL), model, reference_date, horizon, target_end_date,
                    target_group, output_type, output_type_id, value)

    write.csv(template, file, row.names = FALSE)
  }
)

# Validate uploaded file and append/replace in the list
observeEvent(input$outside_model_file, {
  req(combined_results())

  result <- validate_outside_model(
    file         = input$outside_model_file$datapath,
    reference_df = combined_results() |> dplyr::filter(model != "Ensemble"),
    data_type    = forecast_data_types()
  )

  rv$last_outside_model_validation <- result

  if (!is.null(result$data)) {
    model_name <- unique(result$data$model)[1]

    # An outside model must not share a name with one of MicroHub's own
    # configurations or the ensemble: results, members and exports are keyed
    # by name.
    if (tolower(model_name) %in% tolower(c(model_configs()$label, "Ensemble"))) {
      rv$last_outside_model_validation <- list(
        errors = list(name = paste0("\"", model_name, "\" is already the name of a MicroHub model configuration. ",
                                    "Rename the model in your file's model column and upload it again.")),
        warnings = list(), data = NULL)
      return()
    }

    if (model_name %in% names(rv$outside_models)) {
      rv$last_outside_model_validation$replaced <- TRUE
    }

    rv$outside_models[[model_name]]            <- result$data
    rv$outside_model_validations[[model_name]] <- result
  }
})

# Render validation feedback panel for the most recent upload
output$outside_model_validation_ui <- renderUI({
  req(input$outside_model_file)
  result <- rv$last_outside_model_validation
  if (is.null(result)) return(NULL)

  errors   <- result$errors
  warnings <- result$warnings
  panels   <- list()

  if (length(errors) == 0) {
    model_name <- unique(result$data$model)[1]
    n_rows     <- nrow(result$data)
    replaced   <- isTRUE(result$replaced)
    action_msg <- if (replaced) {
      paste0("Updated \u201c", model_name, "\u201d with ", n_rows, " new rows.")
    } else {
      paste0(n_rows, " rows loaded. Select \u201c", model_name,
             "\u201d under Models in the combined forecast above to include it.")
    }
    panels[[1]] <- div(
      style = "background:#d4edda; border:1px solid #c3e6cb; border-radius:4px; padding:10px; margin-top:8px;",
      tags$b(shiny::icon("circle-check", style = "color:#155724;"),
             " ", model_name, " \u2014 passed all checks"),
      tags$p(style = "margin:4px 0 0 0; font-size:.875em; color:#155724;", action_msg)
    )
  } else {
    panels[[length(panels) + 1]] <- div(
      style = "background:#f8d7da; border:1px solid #f5c6cb; border-radius:4px; padding:10px; margin-top:8px;",
      tags$b(shiny::icon("circle-xmark", style = "color:#721c24;"),
             paste0(" ", length(errors), " error(s) \u2014 file was not added")),
      tags$ul(
        style = "margin:6px 0 0 0; padding-left:18px; font-size:.875em; color:#721c24;",
        lapply(unname(errors), tags$li)
      )
    )
  }

  if (length(warnings) > 0) {
    panels[[length(panels) + 1]] <- div(
      style = "background:#fff3cd; border:1px solid #ffeeba; border-radius:4px; padding:10px; margin-top:6px;",
      tags$b(shiny::icon("triangle-exclamation", style = "color:#856404;"),
             paste0(" ", length(warnings), " warning(s)")),
      tags$ul(
        style = "margin:6px 0 0 0; padding-left:18px; font-size:.875em; color:#856404;",
        lapply(unname(warnings), tags$li)
      )
    )
  }

  tagList(panels)
})

# Render the persistent loaded-models list with remove control
output$outside_models_loaded_ui <- renderUI({
  loaded <- rv$outside_models
  if (length(loaded) == 0) return(NULL)

  rows <- lapply(names(loaded), function(nm) {
    n <- nrow(loaded[[nm]])
    tags$div(
      style = "display:flex; align-items:center; gap:6px; padding:3px 0; font-size:.875em;",
      shiny::icon("circle-check", style = "color:#155724;"),
      tags$span(style = "flex:1;", tags$b(nm),
                tags$span(style = "color:#6c757d;", paste0(" \u2014 ", n, " rows")))
    )
  })

  tagList(
    tags$hr(style = "margin:10px 0 8px 0;"),
    tags$p(tags$b("Loaded outside models:"), style = "margin-bottom:6px; font-size:.875em;"),
    tagList(rows),
    tags$div(
      style = "margin-top:8px; display:flex; gap:6px; align-items:center;",
      selectInput(
        "remove_om_select",
        label    = NULL,
        choices  = c("(select to remove)" = "", names(loaded)),
        selected = "",
        width    = "100%"
      ),
      actionButton(
        "remove_om_btn",
        label = NULL,
        icon  = shiny::icon("trash"),
        class = "btn-sm btn-outline-danger",
        title = "Remove selected model"
      )
    )
  )
})

# Remove a loaded outside model when the trash button is clicked
observeEvent(input$remove_om_btn, {
  nm <- input$remove_om_select
  req(nchar(trimws(nm)) > 0)
  rv$outside_models[[nm]]            <- NULL
  rv$outside_model_validations[[nm]] <- NULL
})

## Ensemble model --------------------------------------------------------------

# Update selectizeInput with models that have been run
observe({
  req(combined_results())

  model_choices <- combined_results() |>
    distinct(model) |>
    filter(!model == "Ensemble") |>
    pull(model)

  if (length(model_choices) >= 2) {
    # Show the members the combined forecast on screen was actually built
    # from (the live input may not yet reflect the latest Generate run);
    # otherwise the default, one configuration per model.
    members <- isolate(rv$ensemble_members)
    new_selection <- if (is.null(members)) default_ensemble_members(model_choices, isolate(model_configs())) else
      intersect(members, model_choices)
    updateSelectizeInput(session, "ensemble_models",
                         choices  = model_choices,
                         selected = new_selection,
                         server   = TRUE)
  } else {
    updateSelectizeInput(session, "ensemble_models", choices = NULL, server = TRUE)
  }
})

# Enable run_ensemble button once two models have been selected
observe({
  toggleState("run_ensemble", condition = forecasts_current() && length(input$ensemble_models) >= 2)
})

# Build the ensemble from an explicit set of members/method, store it on `rv`
# (alongside the members/method actually used, so downstream consumers like
# the PDF report never have to guess from whatever the live inputs happen to
# say later), and render its plot + download handler. Shared by the manual
# "Run Ensemble" button below and by the "Run All Default Models" flow
# (server/model_runs.R), which builds a default ensemble automatically once
# the individual models finish.
#
# Returns the ensemble tibble on success, or NULL (leaving `rv$ensemble`
# untouched) if fewer than two of `members` were actually available to
# combine.
run_and_render_ensemble <- function(members, method) {
  req(forecasts_current())
  ensemble_results <- NULL

  withProgress(message = "Combined forecast", value = 0, {
    incProgress(0.1, detail = "Processing...")

    ensemble_results <- build_ensemble(
      forecasts = combined_results(),
      members   = members,
      method    = method,
      data_type = forecast_data_types()
    )

    if (!is.null(ensemble_results) && nrow(ensemble_results) > 0) {
      rv$ensemble         <- ensemble_results
      rv$ensemble_members <- members
      rv$ensemble_method  <- method
    }

    incProgress(1)
  })

  invisible(ensemble_results)
}

observeEvent(input$run_ensemble, {
  req(rv$raw_data)
  available <- setdiff(as.character(unique(combined_results()$model)), "Ensemble")
  members <- intersect(input$ensemble_models, available)
  if (length(members) < 2) {
    showNotification("Choose at least two models that have forecasts for this run.", type = "warning")
    return(invisible(NULL))
  }

  result <- tryCatch(
    run_and_render_ensemble(members = members, method = input$ensemble_method),
    error = function(e) structure(list(), message = conditionMessage(e), class = "ensemble_error")
  )
  if (inherits(result, "ensemble_error") || is.null(result) || nrow(result) == 0) {
    why <- attr(result, "message")
    showNotification(paste0("The combined forecast could not be updated",
      if (!is.null(why) && nzchar(why)) paste0(": ", why) else
        ". The selected models may not share forecast dates, horizons or quantiles.", "."),
      type = "error", duration = NULL)
    return(invisible(NULL))
  }
  showNotification("Combined forecast updated.", type = "message")
})
