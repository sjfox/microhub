# The state of one workflow page ==============================================
# Real-time forecast (`rv`, server/init.R) and Test model performance
# (`retrospective`, server/retrospective.R) keep their data the same way, so
# the shared server code (server/data_setup.R, server/inla_files.R) works on
# either. Each page adds its own fields for its results.
WORKFLOW_STATE_FIELDS <- list(
  # The data in use: as read, and whether it can be run.
  raw_data = NULL,
  valid_data = FALSE,
  # Where it came from, and messages about the last upload.
  upload_name = NULL,
  upload_datapath = NULL,
  upload_note = NULL,
  upload_errors = NULL,
  upload_errors_title = NULL,
  # Data waiting for "Replace current data?" to be confirmed.
  pending_upload = NULL,
  # INFLAenza's optional files, checked against this page's target groups.
  neighbor_graph = NULL,
  neighbor_graph_validation = NULL,
  neighbor_graph_name = NULL,
  season_groups = NULL,
  season_groups_validation = NULL,
  season_groups_name = NULL,
  # For a file of several datasets: each dataset's country and data type to
  # put in its controls when they are next drawn (dataset_settings() in
  # server/data_setup.R), from the upload, a copy or a saved comparison.
  pending_dataset_countries = NULL,
  pending_dataset_types = NULL
)

new_workflow_state <- function(...) {
  fields <- WORKFLOW_STATE_FIELDS
  extra <- list(...)
  overlap <- intersect(names(extra), names(fields))
  if (length(overlap) > 0) stop("Already a shared workflow field: ", paste(overlap, collapse = ", "), call. = FALSE)
  do.call(shiny::reactiveValues, c(fields, extra))
}
