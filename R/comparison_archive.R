# Archives contain data and CSV configuration only. Never execute archive content.
open_comparison_archive <- function(path, destination = tempfile("microhub-project-")) {
  entries <- utils::unzip(path, list = TRUE)
  names <- gsub("\\\\", "/", entries$Name)
  if (length(names) == 0 || any(grepl("(^/|^[A-Za-z]:|(^|/)\\.\\.(/|$))", names)) ||
      any(!is.finite(entries$Length)) || sum(entries$Length) > 2e9 || length(names) > 100000) {
    stop("This archive is empty, too large, or contains unsafe paths.", call. = FALSE)
  }
  # Only the tabular formats produced by the app are needed for restoration.
  files <- entries$Name[grepl("\\.csv$", names, ignore.case = TRUE)]
  if (!"retrospective_source_data.csv" %in% files || !"retrospective_run_configs.csv" %in% files) {
    stop("Choose a comparison ZIP saved by MicroHub.", call. = FALSE)
  }
  dir.create(destination, recursive = TRUE)
  utils::unzip(path, files = files, exdir = destination)
  file.copy(path, paste0(destination, ".zip"))
  destination
}
