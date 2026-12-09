control_section <- function(title, ...) {
  tags$div(
    class = "control-section",
    tags$div(class = "control-section-title", title),
    ...
  )
}

# ui_summary() -----------------------------------------------------------------
# Reads a model tab's short inline summary from www/content/summaries/<name>.txt
# instead of a hardcoded string literal in the ui/tab_*.R file. Plain .txt
# (not .md rendered via includeMarkdown()) on purpose: includeMarkdown() emits
# its own block-level wrapper, which would break the current layout where this
# text sits inline inside a single <p> right before the "More details" link.
ui_summary <- function(name) {
  content_root <- if (exists("modal_registry_root", inherits = TRUE)) {
    modal_registry_root
  } else {
    getwd()
  }
  path <- file.path(content_root, "www", "content", "summaries", paste0(name, ".txt"))
  if (!file.exists(path)) {
    stop(
      "ui_summary(): no summary file found at '", path, "'. ",
      "Add www/content/summaries/", name, ".txt, or fix the name passed in.",
      call. = FALSE
    )
  }
  paste(readLines(path, warn = FALSE), collapse = " ")
}

# modal_info_link() -------------------------------------------------------------
# The single way to create a help-icon / "More details" link for a modal.
# Validates against modal_registry (R/modal_registry.R) at UI-build time, so a
# typo'd or unregistered modal id fails loudly here instead of silently doing
# nothing when clicked. Covers both call shapes used across the app: an
# icon-only info link next to a field label (defaults), and a text link with a
# leading icon (pass label = "..." and icon = icon(...)).
modal_info_link <- function(
  id,
  label = icon("info-circle"),
  icon = NULL,
  style = "margin-left: 5px;",
  prefix = ""
) {
  if (!id %in% modal_registry$id) {
    stop(
      "modal_info_link(): '", id, "' is not in modal_registry ",
      "(see R/modal_registry.R). Add a row there before using this id in the UI.",
      call. = FALSE
    )
  }
  actionLink(inputId = paste0(prefix, id), label = label, icon = icon, style = style)
}

# A help link may appear on both workflows' setup panels; the second copy
# needs its own input id, so it carries this prefix (server/modals.R
# observes both).
MODAL_LINK_PREFIXES <- c("", "compare_", "help_")

model_tab_shell <- function(
  summary_text,
  methodology_link_id,
  controls,
  plot_output,
  download_button,
  controls_title = "Run & Settings",
  plot_help = NULL
) {
  tagList(
    tags$div(
      class = "model-summary-panel",
      p(
        class = "model-summary-text compact-model-summary",
        summary_text,
        " ",
        modal_info_link(
          methodology_link_id,
          label = "More details",
          style = NULL
        )
      )
    ),
    layout_columns(
      col_widths = c(4, 8),
      card(
        class = "app-card controls-card",
        card_header(controls_title),
        controls
      ),
      tags$div(
        class = "model-results-scroll-panel",
        card(
          class = "app-card plot-card",
          card_header("Forecast"),
          if (!is.null(plot_help)) tags$p(class = "plot-helper-text", plot_help),
          plot_output,
          download_button
        )
      )
    )
  )
}

# Explore models: each model's page runs one variant at a time from a form of
# its settings (left) and plots the forecast of the variant picked under
# Forecast shown (right). See server/explore_models.R. `extra` goes in an
# Advanced settings section under the Run button (INFLAenza's files).
explore_model_page <- function(model_id, model_label, summary_name, methodology_link_id, extra = NULL) {
  model_tab_shell(
    summary_text = ui_summary(summary_name),
    methodology_link_id = methodology_link_id,
    controls_title = "Run a variant",
    controls = tagList(
      uiOutput(paste0("explore_form_ui_", model_id)),
      actionButton(paste0("run_", model_id), paste("Run", model_label), class = "btn-primary w-100 mt-2"),
      tags$p(class = "plot-helper-text mt-2",
        "Each variant you run is added to 3. Models, unticked for Generate forecast and comparisons."),
      if (!is.null(extra)) tags$details(class = "model-config-advanced mt-2", tags$summary("Advanced settings"), extra)
    ),
    plot_output = tagList(
      uiOutput(paste0("explore_shown_ui_", model_id)),
      plotOutput(paste0(model_id, "_plots"), height = "720px")
    ),
    download_button = downloadButton(paste0(model_id, "_plot_download"), "Download this plot (.png)"),
    plot_help = NULL
  )
}

# Shared setup panel pieces ----------------------------------------------------
# Real-time forecast > 1. Data & run and Test model performance > 1. Data &
# setup are built from these, so the two panels have the same sections,
# fields, labels and help in the same order. `p` is the workflow's input id
# prefix ("" or "retrospective_"); `help` is its help-link prefix ("" or
# "compare_", see MODAL_LINK_PREFIXES).

setup_section <- function(number, title) {
  tags$div(class = "setup-section-title", tags$strong(paste0(number, ". ", title)))
}

setup_data_block <- function(file_id, example_id, status_id, template_choices, template_choice_id,
                             template_download_id, help = "", extras = NULL) {
  tagList(
    fileInput(file_id, "Upload weekly data", accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv")),
    actionButton(example_id, "Try example data", class = "btn-outline-primary btn-sm mb-2"),
    extras,
    uiOutput(status_id),
    tags$details(tags$summary("Need a template?"),
      helpText("Download the template and replace the example data with your own."),
      modal_info_link("modal_template", label = " See instructions for using the data template.",
                      icon = icon("circle-info"), style = "font-size: .875em;", prefix = help),
      radioButtons(template_choice_id, NULL, template_choices),
      downloadButton(template_download_id, "Download data template"))
  )
}

setup_data_type_field <- function(p = "", help = "") {
  radioButtons(paste0(p, "data_type"), tagList("Data type", modal_info_link("modal_data_type", prefix = help)),
               c("Counts" = "count", "Proportion (0-1)" = "proportion"), "count", inline = TRUE)
}

# `choices`: the countries (epizone_choices in app.R, passed in because
# shiny::runApp keeps app.R's objects out of these helpers' reach).
setup_country_field <- function(choices, p = "", help = "") {
  tagList(
    selectizeInput(paste0(p, "country_select"),
      tagList("Country / seasonal pattern", modal_info_link("modal_seasonality", prefix = help)),
      choices = choices, selected = "Paraguay", width = "100%",
      options = list(placeholder = "Type to search countries\u2026", maxOptions = length(choices))),
    uiOutput(paste0(p, "zone_badge_ui")),
    # Hidden: read by the models as the seasonality zone.
    shinyjs::hidden(radioButtons(paste0(p, "seasonality"), NULL, c("A", "B", "C", "D", "E"), "E"))
  )
}

setup_weeks_ahead_field <- function(id, help = "") {
  numericInput(id, tagList("Weeks ahead", modal_info_link("modal_forecast_horizon", prefix = help)),
               value = 4, min = 1, max = 6)
}

setup_data_to_drop_field <- function(p = "", help = "", note = NULL) {
  tagList(
    selectInput(paste0(p, "data_to_drop"),
      tagList("Exclude recent incomplete weeks", modal_info_link("modal_data_drop", prefix = help)),
      choices = c("0 weeks", "1 week" = "1 week", "2 weeks" = "2 week", "3 weeks" = "3 week", "4 weeks" = "4 week"),
      selected = "0 weeks"),
    note
  )
}

# Advanced settings: seasons left out of training and the growth limit.
setup_seasons_growth <- function(p = "") {
  tags$details(tags$summary("Seasons left out and growth limit"),
    # Choices are filled in from the uploaded data.
    checkboxGroupInput(paste0(p, "excluded_seasons"), "Seasons to leave out of training", choices = character(0)),
    uiOutput(paste0(p, "excluded_seasons_help_ui")),
    actionLink(paste0(p, "exclude_pandemic_seasons"), "Leave out the COVID-19 pandemic seasons"),
    tags$span(HTML(" &middot; ")),
    actionLink(paste0(p, "exclude_no_seasons"), "Use all seasons"),
    tags$hr(),
    checkboxInput(paste0(p, "limit_growth"), "Limit implausibly fast growth (recommended)", value = TRUE),
    helpText("Keeps each model's forecast range below the fastest week-to-week rises seen in the data (99th percentile). Baseline models are left unchanged."))
}

# 3. Models: save, load or reset the shared configuration list. `suffix`
# tells the two pages' buttons apart ("" or "_compare").
setup_model_settings_files <- function(suffix = "") {
  tags$details(tags$summary("Save, load or reset model settings"),
    helpText("Saves the model configurations and their ticks, to reuse later or share with colleagues. A loaded file can be added to the list or replace it. Data and other settings are not included."),
    downloadButton(paste0("download_model_settings", suffix), "Save settings (.json)", class = "btn-sm btn-outline-secondary"),
    fileInput(paste0("upload_model_settings", suffix), "Load settings", accept = ".json"),
    actionButton(paste0("reset_model_configs", suffix), "Reset to recommended settings", class = "btn-sm btn-outline-secondary"))
}

# The run button, after the settings so they are reviewed before every run:
# a line saying what will run, the button, View results, then status.
setup_run_area <- function(summary_id, run_id, run_label, view_id, ...) {
  tagList(
    tags$hr(),
    uiOutput(summary_id),
    div(class = "forecast-actions",
        actionButton(run_id, run_label, class = "btn-primary btn-lg w-100"),
        actionButton(view_id, "View results", class = "btn-outline-primary w-100 mt-2")),
    ...
  )
}

# The banner above a workflow's steps when the results shown no longer match
# the setup: "settings" (run again from scratch) or "models" (only the model
# selection changed; the results are still valid for what they contain).
results_freshness_banner <- function(level = c("settings", "models"), text) {
  level <- match.arg(level)
  div(class = if (level == "settings") "alert alert-warning" else "alert alert-info", role = "status",
      strong(if (level == "settings") "Settings changed. " else "Model selection changed. "), text)
}

# INFLAenza neighbour-graph and seasonal-group files -------------------------
# Both workflows take the same two optional files (server/inla_files.R).
INLA_FILE_KINDS <- list(
  neighbor_graph = list(noun = "neighbor graph", title = "Neighbor graph",
                        describe = function(data) paste0(nrow(data), " neighbor pair(s)")),
  season_groups = list(noun = "seasonal groups", title = "Seasonal groups",
                       describe = function(data) paste0(nrow(data), " target group(s) assigned across ",
                                                        length(unique(data$season_group)), " named group(s)"))
)

# The message under a file input: its errors, or what was loaded plus how to
# use it (`use_hint`, which differs by page) and any warnings.
inla_file_status_ui <- function(kind, validation, data, name, use_hint = NULL) {
  if (is.null(validation)) return(NULL)
  spec <- INLA_FILE_KINDS[[kind]]
  if (length(validation$errors) > 0) {
    return(div(class = "alert alert-danger",
      icon("circle-exclamation", style = "margin-right:2px"),
      tags$strong(paste0(length(validation$errors), " error(s): the ", spec$noun, " ",
                         if (kind == "season_groups") "were" else "was", " not added")),
      tags$ul(lapply(unlist(validation$errors, recursive = TRUE), tags$li))))
  }
  tagList(
    div(class = "alert alert-success",
      icon("circle-check", style = "margin-right:2px"),
      paste0(spec$title, " loaded", if (!is.null(name)) paste0(" (", name, ")") else "",
             ": ", spec$describe(data), ". ", use_hint %||% "")),
    if (length(validation$warnings) > 0) {
      div(class = "alert alert-warning",
        icon("triangle-exclamation", style = "margin-right:2px"),
        tags$ul(lapply(unlist(validation$warnings, recursive = TRUE), tags$li)))
    }
  )
}

# The data panel's target group card (data_group_picker() in
# server/data_setup.R): previous/next buttons around a search box, and "n of N".
# The dataset picker above it, for a file of several datasets; shown only
# when the data have more than one (data_panel_selection()).
data_dataset_picker_ui <- function(select_id) {
  conditionalPanel(paste0("output.", select_id, "_shown"), data_group_picker_ui(select_id, "Dataset"))
}

data_group_picker_ui <- function(select_id, title = "Target group") {
  card(card_header(title),
    layout_columns(col_widths = c(2, 8, 2),
      actionButton(paste0(select_id, "_previous"), NULL, icon = icon("chevron-left"), width = "100%", title = "Previous"),
      selectizeInput(select_id, label = NULL, choices = NULL, width = "100%",
                     options = list(placeholder = paste0("Choose ", tolower(title), "..."), maxOptions = 12L)),
      actionButton(paste0(select_id, "_next"), NULL, icon = icon("chevron-right"), width = "100%", title = "Next")),
    uiOutput(paste0(select_id, "_position")))
}
