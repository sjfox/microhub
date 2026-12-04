#!/usr/bin/env Rscript
# MicroHub model validation suite =============================================
#
# Runs retrospective forecasts for every model on real surveillance data and
# scores them, using exactly the same model code the app runs
# (retrospective_model_runners() in R/retrospective.R).
#
# Usage (from the repository root):
#   Rscript validation/fetch_data.R             # once: download data
#   Rscript validation/run_suite.R --plan       # list jobs, estimate run time
#   Rscript validation/run_suite.R --pilot      # 2 forecast dates per job
#   Rscript validation/run_suite.R --workers 28 # full run (resumes if stopped)
#   Rscript validation/summarize.R              # build the report
#
# Options:
#   --run NAME        results folder name under validation/results (default: full / pilot)
#   --only PATTERN    only run jobs whose id matches this regular expression
#   --workers N       parallel R processes (default: cores - 2)
#   --every N         use every Nth forecast date (default 1 = weekly)
#   --models a,b,c    model ids (default: all models, see MODELS below)
#   --chunk N         forecast dates per parallel task (default 8)
#   --train-start DATE  train on data from this date only (default 2022-03-01),
#                     leaving out pre-pandemic and pandemic years; "all" uses
#                     all history. Scoring still uses the full data. Jobs whose
#                     disease matches --train-start-except (default "covid")
#                     keep all history. Validation only: the app itself always
#                     trains on whatever data the user loads.
#   --train-start-except REGEX  diseases exempt from --train-start
#   --starima-variants  also run the alternative STArima structures in
#                     validation/starima_variants.R (scored, not ensembled)
#
# Each job is one dataset (a disease x set of locations), run through the
# app's standard retrospective pipeline on the final data. A job's forecast
# dates are split into chunks that run in parallel (each forecast date is
# independent, so this gives the same result as one run); finished chunks are
# skipped on rerun, so an interrupted run resumes.

suppressPackageStartupMessages({
  library(dplyr); library(readr); library(lubridate); library(tidyr)
  library(purrr); library(tibble); library(stringr)
})

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(flag, default = NULL) {
  i <- match(flag, args)
  if (is.na(i) || i == length(args)) default else args[[i + 1]]
}
has_flag <- function(flag) flag %in% args

PILOT   <- has_flag("--pilot")
PLAN    <- has_flag("--plan")
RUN     <- arg_value("--run", if (PILOT) "pilot" else "full")
ONLY    <- arg_value("--only", NULL)
EVERY   <- as.integer(arg_value("--every", "1"))
WORKERS <- as.integer(arg_value("--workers", as.character(max(1, parallel::detectCores() - 2))))
CHUNK   <- as.integer(arg_value("--chunk", "8"))
# Default chosen from the Dec 2026 comparison (results/compare_all_history_vs_from_2022):
# training from March 2022 was as accurate or better for every main model.
TRAIN_START <- arg_value("--train-start", "2022-03-01")
TRAIN_START <- if (identical(TRAIN_START, "all")) NULL else as.Date(TRAIN_START)
TRAIN_START_EXCEPT <- arg_value("--train-start-except", "covid")
STARIMA_VARIANTS <- has_flag("--starima-variants")

MODELS <- c("baseline_regular", "baseline_opt", "baseline_seasonal", "inla",
            "calcopycat", "newgbqr", "starima", "fourcat")
if (!is.null(arg_value("--models"))) MODELS <- strsplit(arg_value("--models"), ",")[[1]]
if (STARIMA_VARIANTS) MODELS <- union(MODELS, c("starima_stl_original", "starima_fourier_auto"))

ROOT      <- normalizePath(".")
DATA_DIR  <- file.path(ROOT, "validation", "data")
OUT_DIR   <- file.path(ROOT, "validation", "results", RUN)
HORIZON   <- 4L   # horizons 0-3 relative to the reference date (hub convention)
QUANTILES <- c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99)

stopifnot(file.exists(file.path(ROOT, "app.R")))

# Job definitions =============================================================

# The small territories (not in the forecast hubs) are left out of the US jobs.
US_EXCLUDED <- c("GU", "VI", "AS", "MP")

saturdays <- function(from, to) {
  from <- as.Date(from); to <- as.Date(to)
  first <- from + ((6 - as.integer(format(from, "%u")) %% 7) %% 7)
  seq(first, to, by = "week")
}
sundays <- function(from, to) {
  from <- as.Date(from); to <- as.Date(to)
  first <- from + ((7 - as.integer(format(from, "%u"))) %% 7)
  seq(first, to, by = "week")
}

# Forecast dates are limited to each place's respiratory season, where
# forecasts are actually used. Seasons are MMWR-week windows:
#   northern temperate (US flu and RSV, France): weeks 40-20, early October to
#     mid-May (CDC's influenza season)
#   southern temperate: the same window shifted half a year, weeks 14-46,
#     early April to mid-November
#   tropical: year-round (no consistent season); US COVID-19 is also year-round
NORTH_SEASON <- c(40L, 20L)
SOUTH_SEASON <- c(14L, 46L)
in_season <- function(dates, weeks) {
  w <- MMWRweek::MMWRweek(dates)[["MMWRweek"]]
  keep <- if (weeks[[1]] <= weeks[[2]]) w >= weeks[[1]] & w <= weeks[[2]] else w >= weeks[[1]] | w <= weeks[[2]]
  dates[keep]
}

# US (reference dates are Saturdays): the 2024-25 and 2025-26 seasons.
US_REFS     <- saturdays("2024-10-05", "2026-09-26")        # COVID-19, year-round
US_FLU_REFS <- in_season(US_REFS, NORTH_SEASON)
# RSV: the 2025-26 season only. The RSV series starts in late 2023 and reporting
# became mandatory in Nov 2024, so early 2024-25 forecasts had under a year of
# history (Copycat could not run at all before Dec 2024).
US_RSV_REFS <- in_season(saturdays("2025-10-04", "2026-09-26"), NORTH_SEASON)
# WHO (reference dates are Sundays): the 2025 and 2026 southern seasons, the
# same span year-round for the tropics, and France's 2024-25 and 2025-26 winters.
WHO_REFS   <- sundays("2025-03-02", "2026-11-15")
SH_REFS    <- in_season(WHO_REFS, SOUTH_SEASON)
TROP_REFS  <- WHO_REFS
NH_REFS    <- in_season(sundays("2024-10-06", "2026-09-27"), NORTH_SEASON)

who_zone <- c(AUS = "E", CHL = "E", ARG = "E", PRY = "E", ZAF = "E", URY = "E",
              SGP = "C", BRA = "D", COL = "D", PER = "D", THA = "D", FRA = "A")
who_role <- c(AUS = "Southern temperate", CHL = "Southern temperate", ARG = "Southern temperate",
              PRY = "Southern temperate", ZAF = "Southern temperate", URY = "Southern temperate",
              SGP = "Tropical", BRA = "Tropical", COL = "Tropical", PER = "Tropical",
              THA = "Tropical", FRA = "Northern temperate")

build_jobs <- function() {
  # One dataset per disease: national, 50 states, DC and Puerto Rico.
  us <- purrr::map_dfr(c("flu", "covid", "rsv"), function(d) {
    data_file <- sprintf("us_%s_latest.csv", d)
    locs <- readr::read_csv(file.path(DATA_DIR, data_file), show_col_types = FALSE,
                            col_select = "target_group")$target_group |> unique() |> sort()
    tibble(job_id = sprintf("us_%s", d), source = "US NHSN", disease = d,
           geography = "National, states, DC and PR", groups = list(setdiff(locs, US_EXCLUDED)),
           seasonality = "A", data_file = data_file, ref_dates = list(switch(d, flu = US_FLU_REFS, rsv = US_RSV_REFS, US_REFS)),
           data_to_drop = 0L)
  })

  who_refs <- function(iso) {
    switch(who_role[[iso]], "Northern temperate" = NH_REFS, "Southern temperate" = SH_REFS, TROP_REFS)
  }

  flunet <- tibble(iso = names(who_zone)) |>
    transmute(job_id = paste0("who_flu_", iso), source = "WHO FluNet", disease = "flu",
              geography = paste(who_role[iso], iso, sep = ": "), groups = as.list(iso),
              seasonality = unname(who_zone[iso]), data_file = paste0("who_", iso, ".csv"),
              ref_dates = purrr::map(iso, who_refs),
              data_to_drop = 1L)

  sari_iso <- c("CHL", "ARG", "PRY", "ZAF", "BRA", "COL")
  sari <- tibble(iso = sari_iso) |>
    transmute(job_id = paste0("who_sari_", iso), source = "WHO FluID SARI", disease = "sari",
              geography = paste(who_role[iso], iso, sep = ": "), groups = as.list(paste(iso, "SARI")),
              seasonality = unname(who_zone[iso]), data_file = paste0("who_sari_", iso, ".csv"),
              ref_dates = purrr::map(iso, who_refs), data_to_drop = 1L)

  dplyr::bind_rows(us, flunet, sari) |>
    dplyr::mutate(train_start = if (is.null(TRAIN_START)) as.Date(NA) else
      dplyr::if_else(grepl(TRAIN_START_EXCEPT, disease), as.Date(NA), TRAIN_START))
}

# Running one job ===============================================================

load_app_code <- function(root) {
  suppressPackageStartupMessages({
    library(dplyr); library(readr); library(lubridate); library(tidyr); library(purrr)
    library(forcats); library(tibble); library(stringr); library(ggplot2); library(cowplot)
    library(epiprocess); library(simplets); library(mgcv); library(gam); library(splines)
    library(INLA); library(MMWRweek); library(lightgbm); library(slider)
  })
  old <- setwd(root); on.exit(setwd(old))
  for (f in c("baseline-regular.R", "baseline-seasonal.R", "STArima.R", "inla.R",
              "CalCopycat.R", "newGBQR_main_fxns.R", "newGBQR_helper_fxns.R", "parGBQR.R",
              "plot.R", "utils.R", "data_utils.R", "validate_neighbor_graph.R",
              "validate_season_groups.R", "FourCAT.R", "ensemble.R", "forecast_checks.R",
              "retrospective.R", "model_configs.R")) {
    source(file.path("R", f), local = globalenv())
  }
  # FourCAT looks for its checkpoints relative to the app folder.
  assign("FOURCAT_CKPT_DIR", file.path(root, "data", "fourcat_checkpoints"), envir = globalenv())
  invisible(TRUE)
}

# Running one chunk of a job ====================================================
# A task is one job (dataset) with a subset of its forecast dates. Results go
# to <job>/chunks/<k>/; merge_job() combines them once every chunk is done.

run_task <- function(task, root, out_dir, models, horizon, quantiles) {
  chunk_dir <- file.path(out_dir, task$job_id, "chunks", sprintf("%02d", task$chunk))
  done_flag <- file.path(chunk_dir, "DONE")
  if (file.exists(done_flag)) return(list(task = task))
  unlink(chunk_dir, recursive = TRUE)
  dir.create(chunk_dir, recursive = TRUE, showWarnings = FALSE)
  log_file <- file.path(chunk_dir, "log.txt")
  log <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n", file = log_file, append = TRUE)

  load_app_code(root)
  groups <- task$groups[[1]]
  data <- readr::read_csv(file.path(root, "validation", "data", task$data_file), show_col_types = FALSE) |>
    dplyr::mutate(date = as.Date(date), target_group = as.character(target_group)) |>
    dplyr::filter(target_group %in% groups)
  # Optional training start (--train-start): older weeks are never seen by any
  # model. Scoring (summarize.R) reads the full data file, so truth is unchanged.
  if (!is.na(task$train_start)) data <- dplyr::filter(data, date >= task$train_start)
  refs <- task$refs[[1]]

  settings <- retrospective_default_settings(has_population = FALSE)
  runners <- retrospective_model_runners(settings)
  variant_ids <- grep("^starima_", models, value = TRUE)
  if (length(variant_ids) > 0) {
    source(file.path(root, "validation", "starima_variants.R"), local = globalenv())
    runners <- c(runners, starima_variant_runners()[variant_ids])
  }
  timing <- list()
  for (m in names(runners)) {
    local({
      m <- m
      inner <- runners[[m]]$run
      runners[[m]]$run <<- function(...) {
        t0 <- Sys.time()
        res <- inner(...)
        timing[[length(timing) + 1]] <<- tibble::tibble(model_id = m, seconds = as.numeric(Sys.time() - t0, units = "secs"))
        res
      }
    })
  }

  log("start", task$job_id, "chunk", task$chunk, "groups:", length(groups), "dates:", length(refs))
  t0 <- Sys.time()
  # The app's standard retrospective pipeline: for each forecast date the
  # models are trained on the final data before that date (minus data_to_drop
  # weeks).
  res <- run_retrospective_forecasts(
    data = data,
    reference_dates = refs,
    models = models,
    horizon = horizon,
    seasonality = task$seasonality,
    quantiles_needed = quantiles,
    output_dir = file.path(chunk_dir, "retro"),
    runners = runners,
    reference_model = "Regular Baseline",
    # Same members as the app's "Generate forecast" ensemble: the standard
    # non-baseline models (development models are scored but not ensembled).
    ensemble_models = c("INFLAenza", "Copycat", "flexGBQR", "STArima"),
    auto_ensemble = FALSE,
    data_to_drop = task$data_to_drop,
    progress_callback = function(i, n, d) log("date", i, "of", n, format(d))
  )
  elapsed <- as.numeric(Sys.time() - t0, units = "secs")
  log("finished in", round(elapsed), "seconds; failures:", nrow(res$failures))

  saveRDS(res$forecasts, file.path(chunk_dir, "forecasts.rds"))
  saveRDS(res$failures, file.path(chunk_dir, "failures.rds"))
  saveRDS(dplyr::bind_rows(timing), file.path(chunk_dir, "timing.rds"))
  saveRDS(elapsed, file.path(chunk_dir, "elapsed.rds"))
  unlink(file.path(chunk_dir, "retro"), recursive = TRUE)
  unlink(file.path(chunk_dir, "retro.zip"))
  file.create(done_flag)
  list(task = task)
}

# Combine a job's chunks into <job>/forecasts.rds etc. (read by summarize.R).
merge_job <- function(job, n_chunks, out_dir) {
  job_dir <- file.path(out_dir, job$job_id)
  chunk_dirs <- file.path(job_dir, "chunks", sprintf("%02d", seq_len(n_chunks)))
  if (!all(file.exists(file.path(chunk_dirs, "DONE")))) return(FALSE)
  read_all <- function(f) dplyr::bind_rows(lapply(file.path(chunk_dirs, f), readRDS))
  saveRDS(read_all("forecasts.rds"), file.path(job_dir, "forecasts.rds"))
  saveRDS(read_all("failures.rds"), file.path(job_dir, "failures.rds"))
  saveRDS(read_all("timing.rds"), file.path(job_dir, "timing.rds"))
  elapsed <- sum(vapply(file.path(chunk_dirs, "elapsed.rds"), readRDS, numeric(1)))
  saveRDS(list(job = job |> dplyr::select(-ref_dates), n_dates = length(job$ref_dates[[1]]),
               elapsed = elapsed, n_failures = nrow(readRDS(file.path(job_dir, "failures.rds")))),
          file.path(job_dir, "summary.rds"))
  file.create(file.path(job_dir, "DONE"))
  TRUE
}

# Main ==========================================================================

select_refs <- function(job) {
  refs <- job$ref_dates[[1]]
  last <- max(readr::read_csv(file.path(DATA_DIR, job$data_file), show_col_types = FALSE, col_select = "date")$date)
  refs <- refs[refs <= last]
  refs <- refs[seq(1, length(refs), by = EVERY)]
  if (PILOT) refs <- refs[unique(round(c(0.3, 0.8) * length(refs)))]
  refs
}

prepare_jobs <- function(jobs) {
  jobs$ref_dates <- lapply(split(jobs, seq_len(nrow(jobs))), select_refs)
  jobs |> dplyr::mutate(n_groups = lengths(groups), n_dates = lengths(ref_dates))
}

jobs <- build_jobs()
if (!is.null(ONLY)) jobs <- jobs |> dplyr::filter(grepl(ONLY, job_id))
jobs <- prepare_jobs(jobs)

if (PLAN) {
  print(jobs |> dplyr::select(job_id, geography, n_groups, n_dates, seasonality, data_to_drop, train_start), n = Inf)
  cat(sprintf("\n%d jobs, %d forecast dates in total, %d models\n", nrow(jobs), sum(jobs$n_dates), length(MODELS)))
  quit(status = 0)
}

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
info_path <- file.path(OUT_DIR, "run_info.rds")
# A partial rerun (--only) keeps the original run's full job list.
if (is.null(ONLY) || !file.exists(info_path)) {
  saveRDS(list(models = MODELS, horizon = HORIZON, quantiles = QUANTILES, every = EVERY,
               pilot = PILOT, started = Sys.time(), jobs = prepare_jobs(build_jobs()),
               training_data = "final data, standard retrospective pipeline",
               train_start = TRAIN_START, train_start_except = TRAIN_START_EXCEPT,
               git = system("git rev-parse HEAD", intern = TRUE)),
          info_path)
}

# Split every job's forecast dates into chunks; biggest tasks first.
jobs <- jobs |> dplyr::filter(!file.exists(file.path(OUT_DIR, job_id, "DONE")))
tasks <- purrr::map_dfr(split(jobs, seq_len(nrow(jobs))), function(job) {
  refs <- job$ref_dates[[1]]
  pieces <- split(refs, ceiling(seq_along(refs) / CHUNK))
  job[rep(1, length(pieces)), ] |>
    dplyr::mutate(chunk = seq_along(pieces), refs = unname(pieces), n_chunks = length(pieces))
})
if (nrow(tasks) == 0) { cat("All jobs already done in", OUT_DIR, "\n"); quit(status = 0) }
tasks <- tasks |> dplyr::arrange(dplyr::desc(n_groups * lengths(refs)))
cat(sprintf("Running %d jobs as %d tasks on %d workers -> %s\n", nrow(jobs), nrow(tasks), WORKERS, OUT_DIR))

Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1")
cl <- parallel::makePSOCKcluster(min(WORKERS, nrow(tasks)))
on.exit(parallel::stopCluster(cl), add = TRUE)
parallel::clusterExport(cl, c("load_app_code", "run_task", "ROOT", "OUT_DIR", "MODELS", "HORIZON", "QUANTILES"))
results <- parallel::clusterApplyLB(cl, split(tasks, seq_len(nrow(tasks))), function(task) {
  tryCatch(
    run_task(task, ROOT, OUT_DIR, MODELS, HORIZON, QUANTILES),
    error = function(e) {
      d <- file.path(OUT_DIR, task$job_id, "chunks", sprintf("%02d", task$chunk))
      dir.create(d, recursive = TRUE, showWarnings = FALSE)
      writeLines(conditionMessage(e), file.path(d, "ERROR.txt"))
      list(task = task, error = conditionMessage(e))
    }
  )
})
errs <- purrr::keep(results, ~ !is.null(.x$error))
merged <- vapply(split(jobs, seq_len(nrow(jobs))), function(job) {
  merge_job(job, max(tasks$n_chunks[tasks$job_id == job$job_id]), OUT_DIR)
}, logical(1))
cat(sprintf("Done: %d of %d jobs complete, %d task-level errors\n", sum(merged), nrow(jobs), length(errs)))
for (e in errs) cat(" -", e$task$job_id, "chunk", e$task$chunk, ":", e$error, "\n")
