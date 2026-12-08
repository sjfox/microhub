# Opening a saved comparison, as the .zip from Save comparison or as that zip
# unzipped into a folder. Saved comparisons contain data and CSV settings
# only: never execute their content, and copy only the CSV files.

COMPARISON_REQUIRED_FILES <- c("retrospective_source_data.csv", "retrospective_run_configs.csv")
COMPARISON_MAX_BYTES <- 2e9
COMPARISON_MAX_FILES <- 100000

# Paths (relative, "/"-separated) that are safe to recreate in a folder.
comparison_paths_safe <- function(paths) {
  length(paths) > 0 && !any(is.na(paths)) &&
    !any(grepl("(^/|^[A-Za-z]:|(^|/)\\.\\.(/|$))", paths))
}

open_comparison_archive <- function(path, destination = tempfile("microhub-project-")) {
  entries <- utils::unzip(path, list = TRUE)
  names <- gsub("\\\\", "/", entries$Name)
  if (!comparison_paths_safe(names) || any(!is.finite(entries$Length)) ||
      sum(entries$Length) > COMPARISON_MAX_BYTES || length(names) > COMPARISON_MAX_FILES) {
    stop("This archive is empty, too large, or contains unsafe paths.", call. = FALSE)
  }
  # Only the tabular formats produced by the app are needed for restoration.
  files <- entries$Name[grepl("\\.csv$", names, ignore.case = TRUE)]
  if (!all(COMPARISON_REQUIRED_FILES %in% files)) {
    stop("Choose a comparison ZIP saved by MicroHub.", call. = FALSE)
  }
  dir.create(destination, recursive = TRUE)
  utils::unzip(path, files = files, exdir = destination)
  file.copy(path, paste0(destination, ".zip"))
  destination
}

# A folder chosen in the browser arrives as uploaded files (`files`: Shiny's
# fileInput data frame of name, size, datapath) plus each file's path inside
# the chosen folder (`relative_paths`, e.g. "my-comparison/Flu/retrospective_
# 2025-11-01.csv"), in the same order. The comparison is the shallowest
# folder holding its required files, so choosing the comparison folder or
# the folder just above it both work. Its CSV files, with their subfolders
# (one per dataset when a file held several), are copied into
# `destination`, which is opened like an extracted zip; a zip of it is
# written so Save comparison works as usual.
open_comparison_folder <- function(files, relative_paths, destination = tempfile("microhub-project-")) {
  relative_paths <- gsub("\\\\", "/", as.character(relative_paths))
  if (is.null(files) || nrow(files) == 0 || length(relative_paths) != nrow(files) ||
      !all(basename(relative_paths) == files$name)) {
    stop("The folder could not be read. Choose it again.", call. = FALSE)
  }
  if (!comparison_paths_safe(relative_paths) || sum(files$size, na.rm = TRUE) > COMPARISON_MAX_BYTES ||
      nrow(files) > COMPARISON_MAX_FILES) {
    stop("This folder is too large or contains unsafe paths.", call. = FALSE)
  }
  dirs <- dirname(relative_paths)
  roots <- unique(dirs[basename(relative_paths) == COMPARISON_REQUIRED_FILES[[1]]])
  roots <- roots[vapply(roots, function(root) all(file.path(root, COMPARISON_REQUIRED_FILES) %in% relative_paths), logical(1))]
  if (length(roots) == 0) {
    stop("Choose a folder holding a comparison saved by MicroHub (an unzipped Save comparison file).", call. = FALSE)
  }
  depth <- lengths(strsplit(roots, "/", fixed = TRUE))
  if (sum(depth == min(depth)) > 1) {
    stop("This folder holds more than one saved comparison. Choose the folder of just one.", call. = FALSE)
  }
  root <- roots[[which.min(depth)]]
  prefix <- if (identical(root, ".")) "" else paste0(root, "/")
  inside <- startsWith(relative_paths, prefix) & grepl("\\.csv$", relative_paths, ignore.case = TRUE)
  dir.create(destination, recursive = TRUE)
  for (i in which(inside)) {
    target <- file.path(destination, substring(relative_paths[[i]], nchar(prefix) + 1L))
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    file.copy(files$datapath[[i]], target)
  }
  write_retrospective_zip(destination)
  destination
}
