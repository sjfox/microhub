# Data setup shared by both workflows =========================================
# Real-time forecast (server/data_upload.R) and Test model performance
# (server/retrospective.R, server/comparison_data.R) take their data the same
# way, through these helpers. Each page keeps its own state (rv or
# retrospective) with the same fields: raw_data, valid_data, upload_name,
# upload_datapath, upload_note, upload_errors, upload_errors_title and
# pending_upload. Inputs are named by page prefix ("" or "retrospective_").

# Upload ----------------------------------------------------------------------

# Applies check_weekly_upload() (R/data_utils.R) to a page. A file that fails
# is not loaded: its problems are listed and the current data stay. Returns
# TRUE when the file was loaded.
adopt_weekly_upload <- function(state, check, file_info, extra_errors = character()) {
  errors <- c(check$errors, if (isTRUE(check$ok)) extra_errors)
  if (length(errors) > 0) {
    state$upload_errors <- errors
    state$upload_errors_title <- NULL
    return(FALSE)
  }
  state$raw_data <- check$data
  state$valid_data <- TRUE
  state$upload_name <- file_info$name
  state$upload_datapath <- file_info$datapath
  state$upload_errors <- NULL
  state$upload_errors_title <- NULL
  state$upload_note <- if (isTRUE(check$has_groups)) {
    "The data type of each dataset is set from the scale of its values; change it under 2. Settings if that's wrong."
  } else {
    paste0("Data type set to \"", if (identical(check$data_type, "proportion")) "Proportion (0-1)" else "Counts",
           "\" from the scale of your values; change it under 2. Settings if that's wrong.")
  }
  TRUE
}

# The message under Upload weekly data: problems with the last file, then the
# data in use. `example_name`/`example_ui`: the page's example data and its
# description.
data_upload_status_ui <- function(state, example_name = NULL, example_ui = NULL) {
  errors <- if (length(state$upload_errors) > 0) {
    div(class = "alert alert-danger", style = "padding:8px 12px; margin-bottom:8px;",
      icon("circle-exclamation", style = "margin-right:2px"),
      tags$strong(state$upload_errors_title %||% "This file was not loaded. Fix these problems and upload it again:"),
      tags$ul(lapply(state$upload_errors, tags$li)))
  }
  loaded <- if (!is.null(state$raw_data) && !is.null(state$upload_name)) {
    if (!is.null(example_name) && identical(state$upload_name, example_name)) {
      example_ui
    } else {
      div(class = "alert alert-success", style = "padding:8px 12px; margin-bottom:8px;",
        icon("circle-check", style = "margin-right:2px"),
        "Using ", tags$strong(state$upload_name, .noWS = "outside"), ". ", state$upload_note %||% "")
    }
  }
  if (is.null(errors) && is.null(loaded)) return(NULL)
  tagList(errors, loaded)
}

# Changing the data type checks the data in use against it again; data that
# do not fit cannot be run until the type or the data change. `types`: the
# chosen type, or a named list with one per dataset.
recheck_data_type <- function(state, types, group_col = function() NULL) {
  observeEvent(types(), {
    req(state$raw_data)
    errors <- data_type_errors(state$raw_data, types(), group_col())
    state$valid_data <- length(errors) == 0
    state$upload_errors <- if (length(errors) > 0) errors else NULL
    state$upload_errors_title <- if (length(errors) > 0) {
      "Your data do not fit the data type chosen. Change the data type back, or upload data that match it:"
    }
  }, ignoreInit = TRUE)
}

# The country guessed from the file name ("argentina_data.csv"), or `known`.
# Without one the country is Paraguay and, with `warn`, a message asks for
# the right one.
set_upload_country <- function(country_id, file_name, known = NULL, warn = TRUE) {
  country <- known %||% country_from_upload_filename(filename = file_name, epizone_data = epizone_data, default = NA_character_)
  if (is.na(country)) {
    country <- "Paraguay"
    if (warn) {
      showNotification(paste(
        "The file name doesn't include a country, so the seasonal pattern is set to Paraguay.",
        "Please choose your country under \"Country / seasonal pattern\":",
        "it tells the models when your respiratory season usually happens."), type = "warning", duration = NULL)
    }
  }
  updateSelectizeInput(session, country_id, choices = epizone_choices, selected = country)
}

# Replacing data that have results asks first. `pending` (what to load) is
# kept in state$pending_upload until `confirm_id` is clicked; the page's
# observer for it loads it. Returns TRUE when it asked.
ask_before_replacing <- function(state, pending, has_results, confirm_id, cleared) {
  if (!isTRUE(has_results)) return(FALSE)
  state$pending_upload <- pending
  showModal(modalDialog(title = "Replace current data?", tags$p(cleared),
    footer = tagList(modalButton("Keep current data"), actionButton(confirm_id, "Replace data", class = "btn-danger")),
    easyClose = FALSE))
  TRUE
}

# Country and seasonal zone ---------------------------------------------------

# The country chosen sets the (hidden) seasonal zone, shown as a badge.
link_country_to_zone <- function(country_id, seasonality_id, badge_id) {
  observeEvent(input[[country_id]], {
    req(input[[country_id]])
    zone <- epizone_data$epi_zone[epizone_data$COUNTRY == input[[country_id]]]
    if (length(zone) == 1 && !is.na(zone)) updateRadioButtons(session, seasonality_id, selected = zone)
  }, ignoreInit = FALSE)
  output[[badge_id]] <- renderUI({
    req(input[[seasonality_id]])
    zone_badge(input[[seasonality_id]])
  })
}

# The data panel ------------------------------------------------------------

# One target group at a time, with previous/next buttons and "n of N"
# (data_group_picker_ui() in R/ui_helpers.R). Returns the group shown.
data_group_picker <- function(select_id, groups) {
  prev_id <- paste0(select_id, "_previous")
  next_id <- paste0(select_id, "_next")
  observeEvent(groups(), {
    g <- groups()
    req(length(g) > 0)
    current <- isolate(input[[select_id]])
    selected <- if (!is.null(current) && current %in% g) current else if ("Overall" %in% g) "Overall" else g[[1]]
    updateSelectizeInput(session, select_id, choices = g, selected = selected, server = TRUE)
  }, ignoreInit = FALSE)
  move <- function(step) {
    g <- groups()
    req(length(g) > 0)
    at <- match(input[[select_id]], g)
    if (is.na(at)) at <- 1L
    updateSelectizeInput(session, select_id, selected = g[[(at - 1L + step) %% length(g) + 1L]])
  }
  observeEvent(input[[prev_id]], move(-1L))
  observeEvent(input[[next_id]], move(1L))
  selected <- reactive({
    group <- input[[select_id]]
    req(group, group %in% groups())
    group
  })
  output[[paste0(select_id, "_position")]] <- renderUI({
    g <- groups()
    req(length(g) > 0)
    tags$p(class = "plot-helper-text", style = "margin:0;",
           paste0(match(selected(), g), " of ", length(g), ": ", selected()))
  })
  selected
}

# The time series, season comparison and data preview, from reactives.
render_data_plots <- function(ids, data, forecast_date, seasonality, data_to_drop, group,
                              evaluation_window = function() NULL) {
  output[[ids$time_series]] <- renderPlot({
    req(data(), forecast_date(), group())
    plot_uploaded_time_series(raw_data = data(), forecast_date = forecast_date(), data_to_drop = data_to_drop(),
                              target_group = group(), evaluation_window = evaluation_window())
  })
  output[[ids$season]] <- renderPlot({
    req(data(), forecast_date(), seasonality(), group())
    plot_uploaded_resp_season_series(raw_data = data(), forecast_date = forecast_date(), seasonality = seasonality(),
                                     data_to_drop = data_to_drop(), target_group = group())
  })
  output[[ids$preview]] <- renderDT({
    req(data())
    datatable(data() |> dplyr::arrange(dplyr::desc(date)), rownames = FALSE, filter = "top", selection = "none")
  })
}

# The series as the models will see it, shown only when seasons are left out.
render_training_series <- function(prefix, excluded, training, data_type, group) {
  warning_id <- paste0(prefix, "season_join_warning_ui")
  plot_id <- paste0(prefix, "training_series_plot")
  output[[paste0(prefix, "training_series_ui")]] <- renderUI({
    req(length(excluded()) > 0)
    training_series_card(warning_id, plot_id)
  })
  output[[warning_id]] <- renderUI({
    req(length(excluded()) > 0)
    season_join_warning(attr(training(), "season_joins"), data_type())
  })
  output[[plot_id]] <- renderPlot({
    req(length(excluded()) > 0)
    plot_training_series(training(), group())
  })
}
