# INFLAenza's optional neighbour-graph and seasonal-group files, for either
# workflow. `state` is the page's state (rv or retrospective), holding
# <kind>, <kind>_validation and <kind>_name; files are checked against the
# page's own target groups, since the two pages can hold different data.
# Messages: inla_file_status_ui() in R/ui_helpers.R.

set_inla_file <- function(state, kind, data, name = NULL, validation = NULL) {
  state[[kind]] <- data
  state[[paste0(kind, "_name")]] <- if (is.null(data)) NULL else name
  state[[paste0(kind, "_validation")]] <- validation
}

clear_inla_files <- function(state) {
  for (kind in names(INLA_FILE_KINDS)) set_inla_file(state, kind, NULL)
}

# A file saved with a comparison, restored when it is opened.
restore_inla_file <- function(state, kind, data) {
  if (is.null(data)) return(set_inla_file(state, kind, NULL))
  what <- if (kind == "neighbor_graph") " pairs)" else " assignments)"
  set_inla_file(state, kind, data, name = paste0("saved with run (", nrow(data), what),
                validation = list(errors = list(), warnings = list(), data = data))
}

inla_file_upload <- function(kind, input_id, status_id, state, target_groups, use_hint) {
  spec <- INLA_FILE_KINDS[[kind]]
  validate <- switch(kind, neighbor_graph = validate_neighbor_graph, season_groups = validate_season_groups)
  observeEvent(input[[input_id]], {
    file <- input[[input_id]]
    req(file)
    if (is.null(state$raw_data)) {
      set_inla_file(state, kind, NULL, validation = list(
        errors = list(no_data = paste0("Upload your data before the ", spec$noun, ", so group names can be checked against it.")),
        warnings = list(), data = NULL))
      return(invisible(NULL))
    }
    result <- validate(file = file$datapath, target_groups = target_groups())
    set_inla_file(state, kind, result$data, name = file$name, validation = result)
  })
  output[[status_id]] <- renderUI(inla_file_status_ui(
    kind, state[[paste0(kind, "_validation")]], state[[kind]], state[[paste0(kind, "_name")]], use_hint))
}

inla_file_upload("neighbor_graph", "neighbor_graph_file", "neighbor_graph_status_ui", rv, target_groups,
  use_hint = "Use the button below to switch INFLAenza to the spatial structure.")
inla_file_upload("season_groups", "season_groups_file", "season_groups_status_ui", rv, target_groups,
  use_hint = "Use the button below to switch INFLAenza to one curve per seasonal group.")
inla_file_upload("neighbor_graph", "retrospective_neighbor_graph_file", "retrospective_neighbor_graph_status_ui",
  retrospective, retrospective_target_groups,
  use_hint = "To use it, give an INFLAenza configuration the spatial structure under Real-time forecast \u203a Explore models \u203a INFLAenza, then tick it for Compare under 3. Models.")
inla_file_upload("season_groups", "retrospective_season_groups_file", "retrospective_season_groups_status_ui",
  retrospective, retrospective_target_groups,
  use_hint = "To use them, set Seasonality to One curve per seasonal group in an INFLAenza configuration in the Models list.")
