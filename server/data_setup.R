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
    "The data type of each dataset is set from the scale of its values; change it under Settings if that's wrong."
  } else {
    paste0("Data type set to \"", if (identical(check$data_type, "proportion")) "Proportion (0-1)" else "Counts",
           "\" from the scale of your values; change it under Settings if that's wrong.")
  }
  date_note <- tryCatch(
    date_order_note(readr::read_csv(file_info$datapath, col_types = readr::cols(.default = readr::col_character()),
                                    col_select = "date", show_col_types = FALSE, progress = FALSE)$date),
    error = function(e) NULL)
  if (!is.null(date_note)) state$upload_note <- paste(state$upload_note, date_note)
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
  # Only a changed type checks again: `types` also recomputes when new data
  # arrive, and checking then would clear the problems of a file that failed.
  chosen <- reactiveVal(NULL)
  observe({
    t <- types()
    if (!identical(t, isolate(chosen()))) chosen(t)
  })
  observeEvent(chosen(), {
    req(state$raw_data)
    errors <- data_type_errors(state$raw_data, chosen(), group_col())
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

# The data panel for a page whose data may have datasets: a dataset picker
# (<select_id>, shown only with datasets) above the target group picker.
# Returns list(dataset, data, groups, group, zone, data_type): the dataset
# shown (NULL without datasets), its rows, its target groups, the group
# shown, and its zone and data type (the page's own without datasets).
data_panel_selection <- function(prefix, state, settings, zone, data_type) {
  dataset_select <- paste0(prefix, "data_dataset")
  output[[paste0(dataset_select, "_shown")]] <- reactive(length(settings$values()) > 1)
  outputOptions(output, paste0(dataset_select, "_shown"), suspendWhenHidden = FALSE)
  dataset <- data_group_picker(dataset_select, settings$values)
  shown_dataset <- reactive(if (length(settings$values()) == 0) NULL else dataset())
  data <- reactive({
    req(state$raw_data)
    dataset_slice(state$raw_data, shown_dataset())
  })
  groups <- reactive(sort(unique(as.character(data()$target_group))))
  list(
    dataset = shown_dataset, data = data, groups = groups,
    zone = reactive(if (is.null(shown_dataset())) zone() else settings$zones()[[shown_dataset()]] %||% "E"),
    data_type = reactive(if (is.null(shown_dataset())) data_type() else settings$data_types()[[shown_dataset()]] %||% "count")
  )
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

# Several datasets in one file ------------------------------------------------
# A file with a `dataset` column (R/data_utils.R) has a country (seasonal
# zone) and data type per dataset instead of the page's single ones. Both
# pages use dataset_settings(); `prefix` is the page's input prefix ("" or
# "retrospective_").

# A dataset's position among `values` (sorted), as an id suffix: names like
# "A B" and "A-B" would clash if cleaned up into ids.
dataset_dom_id_suffix <- function(value, values) {
  idx <- match(as.character(value), as.character(values))
  if (is.na(idx)) gsub("[^A-Za-z0-9]+", "_", as.character(value)) else as.character(idx)
}
dataset_input_id <- function(prefix, kind, value, values) {
  paste0(prefix, "dataset_", kind, "_", dataset_dom_id_suffix(value, values))
}

# The country whose name appears in a dataset's name ("Argentina", "chile
# ages"), or NA.
country_from_dataset_name <- function(name) {
  country_from_upload_filename(paste0(name, ".csv"), epizone_data, default = NA_character_)
}

# A country in `zone`: the one `name` refers to when it is in that zone,
# else the first.
country_for_zone <- function(zone, name = NULL) {
  named <- if (!is.null(name)) country_from_dataset_name(name) else NA_character_
  if (!is.na(named) && identical(zone_of_country(named), zone)) return(named)
  in_zone <- epizone_data$COUNTRY[epizone_data$epi_zone == zone]
  if (length(in_zone) > 0) in_zone[[1]] else "Paraguay"
}

zone_of_country <- function(country) {
  zone <- epizone_data$epi_zone[epizone_data$COUNTRY == (country %||% "")]
  if (length(zone) == 1 && !is.na(zone)) zone else "E"
}

# Draws <prefix>dataset_settings_ui and hides <prefix>single_settings_block
# (the page's own country and data type) while the data have datasets.
# Returns reactives: col (DATASET_COL or NULL), values, and named lists of
# each dataset's countries, zones and data types (NULL without datasets).
dataset_settings <- function(prefix, state) {
  values <- reactive(dataset_values(state$raw_data))
  col <- reactive(if (length(values()) > 0) DATASET_COL else NULL)
  chosen <- function(kind, default) reactive({
    vs <- values()
    if (length(vs) == 0) return(NULL)
    stats::setNames(lapply(vs, function(v) input[[dataset_input_id(prefix, kind, v, vs)]] %||% default), vs)
  })
  countries <- chosen("country", "Paraguay")
  data_types <- chosen("data_type", "count")
  zones <- reactive(if (is.null(countries())) NULL else lapply(countries(), zone_of_country))

  # The datasets the controls were last drawn for. Control ids are by
  # position, so what a control says is carried over by dataset name, never
  # by position (a new file's first dataset may be a different country).
  drawn_values <- character()
  carried <- function(kind, old_vs) {
    if (length(old_vs) == 0) return(list())
    stats::setNames(lapply(old_vs, function(ov) isolate(input[[dataset_input_id(prefix, kind, ov, old_vs)]])), old_vs)
  }

  output[[paste0(prefix, "dataset_settings_ui")]] <- renderUI({
    vs <- values()
    previous_countries <- carried("country", drawn_values)
    previous_types <- carried("data_type", drawn_values)
    drawn_values <<- vs
    if (length(vs) == 0) return(NULL)
    # What to show, in order: values set by the upload, a copy or a saved
    # comparison; then what the same dataset's controls said; then a country
    # named in the dataset, Paraguay and Counts.
    pending_countries <- isolate(state$pending_dataset_countries)
    pending_types <- isolate(state$pending_dataset_types)
    state$pending_dataset_countries <- NULL
    state$pending_dataset_types <- NULL
    tagList(
      tags$p(class = "plot-helper-text",
        "Your file has several datasets (a 'dataset' column). Each is forecast on its own, with its own country and data type; ",
        "its target groups are fit together as usual.", modal_info_link("modal_seasonality")),
      lapply(vs, function(v) {
        country_id <- dataset_input_id(prefix, "country", v, vs)
        type_id <- dataset_input_id(prefix, "data_type", v, vs)
        badge_id <- dataset_input_id(prefix, "zone_badge", v, vs)
        named <- country_from_dataset_name(v)
        country <- pending_countries[[v]] %||% previous_countries[[v]] %||% (if (!is.na(named)) named) %||% "Paraguay"
        type <- pending_types[[v]] %||% previous_types[[v]] %||% "count"
        output[[badge_id]] <- renderUI(zone_badge(zone_of_country(input[[country_id]] %||% country)))
        tags$div(class = "dataset-settings mb-2",
          tags$strong(v),
          selectizeInput(country_id, "Country / seasonal pattern", choices = epizone_choices, selected = country,
                         width = "100%", options = list(placeholder = "Type to search countries\u2026",
                                                        maxOptions = length(epizone_choices))),
          uiOutput(badge_id),
          radioButtons(type_id, tagList("Data type", modal_info_link("modal_data_type")),
                       c("Counts" = "count", "Proportion (0-1)" = "proportion"), type, inline = TRUE))
      }))
  })
  observeEvent(col(), {
    shinyjs::toggle(id = paste0(prefix, "single_settings_block"), condition = is.null(col()))
  }, ignoreNULL = FALSE)
  # Changing a data type (the page's one, or one per dataset) checks the data
  # again.
  list(col = col, values = values, countries = countries, zones = zones, data_types = data_types)
}

# Each dataset of a page's data with its settings, as a list of
# list(name, country, zone, data_type, data). Without datasets: one entry
# with name NULL and the page's own settings, so callers loop the same way
# either way.
dataset_runs <- function(data, settings, country, zone, data_type) {
  vs <- dataset_values(data)
  if (length(vs) == 0) return(list(list(name = NULL, country = country, zone = zone, data_type = data_type, data = data)))
  lapply(vs, function(v) list(name = v, country = settings$countries()[[v]] %||% "Paraguay",
                              zone = settings$zones()[[v]] %||% "E", data_type = settings$data_types()[[v]] %||% "count",
                              data = dataset_slice(data, v)))
}

# The page's data type setting in the form data_type_errors() takes: one
# type, or one per dataset.
page_data_types <- function(settings, single) {
  reactive(if (is.null(settings$col())) single() else settings$data_types())
}
