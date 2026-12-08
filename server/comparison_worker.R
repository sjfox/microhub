# Isolated R process: the Shiny session stays responsive during model fits.
args <- commandArgs(trailingOnly = TRUE)
job_dir <- args[[1]]
writeLines(as.character(Sys.getpid()), file.path(job_dir, "pid"))
write_job_file <- function(value, name) {
  path <- file.path(job_dir, name)
  tmp <- paste0(path, ".tmp")
  saveRDS(value, tmp)
  if (file.exists(path)) unlink(path)
  file.rename(tmp, path)
}
tryCatch({
  spec <- readRDS(file.path(job_dir, "request.rds"))
  setwd(spec$root)
  source("app.R")
  cancelled <- function() file.exists(file.path(job_dir, "cancel"))
  options(microhub.cancel_requested = cancelled,
          microhub.growth_cap = !isFALSE(spec$growth_cap))
  spec$args$progress_callback <- function(reference_date_index, total_reference_dates, reference_date,
                                         group = NULL, group_index = NULL, total_groups = NULL) {
    write_job_file(paste0(if (!is.null(group)) paste0(group, ": ") else "",
      "Forecast week ", reference_date_index, " of ", total_reference_dates,
      " (", reference_date, ")"), "progress.rds")
  }
  result <- do.call(if (spec$incremental) add_retrospective_run_configs else run_retrospective_forecasts, spec$args)
  readr::write_csv(data.frame(reference_date = spec$args$reference_dates,
    status = if (cancelled()) "stopped" else "complete"), file.path(result$output_dir, "comparison_completion.csv"))
  safeguards <- if (spec$incremental && !is.null(spec$args$existing_result$safeguards))
    spec$args$existing_result$safeguards else spec$safeguards
  if (!is.null(safeguards)) {
    write_retrospective_safeguards(result$output_dir, safeguards)
    result$safeguards <- list(growth_cap = isTRUE(safeguards$growth_cap),
      excluded_seasons = sort(as.integer(safeguards$excluded_seasons)),
      data_to_drop = as.integer(retrospective_null_coalesce(safeguards$data_to_drop, 0L)),
      country = safeguards$country)
  }
  result$zip_path <- write_retrospective_zip(result$output_dir)
  write_job_file(list(result = result, cancelled = cancelled(), error = NULL), "done.rds")
}, error = function(e) {
  write_job_file(list(error = conditionMessage(e)), "done.rds")
})
