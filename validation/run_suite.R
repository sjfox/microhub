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
#
# Each job is one dataset (a disease x set of locations). Jobs run in
# parallel; a finished job is skipped on rerun, so an interrupted run resumes.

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

MODELS <- c("baseline_regular", "baseline_opt", "baseline_seasonal", "inla",
            "calcopycat", "newgbqr", "starima", "copycat", "fourcat")
if (!is.null(arg_value("--models"))) MODELS <- strsplit(arg_value("--models"), ",")[[1]]

ROOT      <- normalizePath(".")
DATA_DIR  <- file.path(ROOT, "validation", "data")
OUT_DIR   <- file.path(ROOT, "validation", "results", RUN)
HORIZON   <- 4L   # horizons 0-3 relative to the reference date (hub convention)
QUANTILES <- c(0.01, 0.025, seq(0.05, 0.95, by = 0.05), 0.975, 0.99)

stopifnot(file.exists(file.path(ROOT, "app.R")))

# Job definitions =============================================================

hhs_regions <- list(
  R01 = c("CT", "ME", "MA", "NH", "RI", "VT"),
  R02 = c("NJ", "NY", "PR", "VI"),
  R03 = c("DE", "DC", "MD", "PA", "VA", "WV"),
  R04 = c("AL", "FL", "GA", "KY", "MS", "NC", "SC", "TN"),
  R05 = c("IL", "IN", "MI", "MN", "OH", "WI"),
  R06 = c("AR", "LA", "NM", "OK", "TX"),
  R07 = c("IA", "KS", "MO", "NE"),
  R08 = c("CO", "MT", "ND", "SD", "UT", "WY"),
  R09 = c("AZ", "CA", "HI", "NV", "AS", "GU", "MP"),
  R10 = c("AK", "ID", "OR", "WA")
)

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

# Two full US seasons (2024-25 and 2025-26), reference dates are Saturdays.
US_REFS <- saturdays("2024-10-05", "2026-09-26")
# Southern-hemisphere 2025 and 2026 seasons; the same window is used for the
# tropics. France covers the 2024-25 and 2025-26 northern winters.
SH_REFS <- sundays("2025-03-02", "2026-11-15")
NH_REFS <- sundays("2024-10-06", "2026-09-27")

who_zone <- c(AUS = "E", CHL = "E", ARG = "E", PRY = "E", ZAF = "E", URY = "E",
              SGP = "C", BRA = "D", COL = "D", PER = "D", THA = "D", FRA = "A")
who_role <- c(AUS = "Southern temperate", CHL = "Southern temperate", ARG = "Southern temperate",
              PRY = "Southern temperate", ZAF = "Southern temperate", URY = "Southern temperate",
              SGP = "Tropical", BRA = "Tropical", COL = "Tropical", PER = "Tropical",
              THA = "Tropical", FRA = "Northern temperate")

build_jobs <- function() {
  us <- purrr::map_dfr(c("flu", "covid", "rsv"), function(d) {
    dplyr::bind_rows(
      tibble(job_id = sprintf("us_%s_national", d), source = "US NHSN", disease = d,
             geography = "National", groups = list("US")),
      tibble(job_id = sprintf("us_%s_%s", d, names(hhs_regions)), source = "US NHSN", disease = d,
             geography = paste("HHS region", sub("R0?", "", names(hhs_regions))),
             groups = unname(hhs_regions))
    ) |>
      mutate(seasonality = "A", data_file = sprintf("us_%s_latest.csv", d),
             vintage_file = sprintf("us_%s_vintages.csv.gz", d),
             ref_dates = list(US_REFS), data_to_drop = 0L)
  })

  flunet <- tibble(iso = names(who_zone)) |>
    transmute(job_id = paste0("who_flu_", iso), source = "WHO FluNet", disease = "flu",
              geography = paste(who_role[iso], iso, sep = ": "), groups = as.list(iso),
              seasonality = unname(who_zone[iso]), data_file = paste0("who_", iso, ".csv"),
              vintage_file = NA_character_,
              ref_dates = purrr::map(iso, ~ if (.x == "FRA") NH_REFS else SH_REFS),
              data_to_drop = 1L)

  sari_iso <- c("CHL", "ARG", "PRY", "ZAF", "BRA", "COL")
  sari <- tibble(iso = sari_iso) |>
    transmute(job_id = paste0("who_sari_", iso), source = "WHO FluID SARI", disease = "sari",
              geography = paste(who_role[iso], iso, sep = ": "), groups = as.list(paste(iso, "SARI")),
              seasonality = unname(who_zone[iso]), data_file = paste0("who_sari_", iso, ".csv"),
              vintage_file = NA_character_, ref_dates = list(SH_REFS), data_to_drop = 1L)

  dplyr::bind_rows(us, flunet, sari)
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
  for (f in c("baseline-regular.R", "baseline-seasonal.R", "STArima.R", "inla.R", "copycat.R",
              "CalCopycat.R", "newGBQR_main_fxns.R", "newGBQR_helper_fxns.R", "parGBQR.R",
              "plot.R", "utils.R", "data_utils.R", "validate_neighbor_graph.R",
              "validate_season_groups.R", "FourCAT.R", "ensemble.R", "forecast_checks.R",
              "retrospective.R")) {
    source(file.path("R", f), local = globalenv())
  }
  # FourCAT looks for its checkpoints relative to the app folder.
  assign("FOURCAT_CKPT_DIR", file.path(root, "data", "fourcat_checkpoints"), envir = globalenv())
  invisible(TRUE)
}

run_job <- function(job, root, out_dir, models, horizon, quantiles, every, pilot) {
  job_dir <- file.path(out_dir, job$job_id)
  done_flag <- file.path(job_dir, "DONE")
  if (file.exists(done_flag)) return(readRDS(file.path(job_dir, "summary.rds")))
  unlink(job_dir, recursive = TRUE)
  dir.create(job_dir, recursive = TRUE, showWarnings = FALSE)
  log_file <- file.path(job_dir, "log.txt")
  log <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n", file = log_file, append = TRUE)

  load_app_code(root)
  data_dir <- file.path(root, "validation", "data")
  groups <- job$groups[[1]]
  truth <- readr::read_csv(file.path(data_dir, job$data_file), show_col_types = FALSE) |>
    dplyr::mutate(date = as.Date(date), target_group = as.character(target_group)) |>
    dplyr::filter(target_group %in% groups)

  training_data_fn <- NULL
  if (!is.na(job$vintage_file)) {
    vint <- readr::read_csv(file.path(data_dir, job$vintage_file), show_col_types = FALSE) |>
      dplyr::mutate(as_of = as.Date(as_of), date = as.Date(date), target_group = as.character(target_group)) |>
      dplyr::filter(target_group %in% groups)
    as_of_dates <- sort(unique(vint$as_of))
    no_vintage_groups <- setdiff(groups, unique(vint$target_group))
    # Data as published on the Wednesday before each Saturday reference date
    # (the hubs' forecast deadline). Before the first snapshot, and for
    # territories that have no snapshots, fall back to the final data.
    training_data_fn <- function(reference_date) {
      cutoff <- as.Date(reference_date) - 3
      avail <- as_of_dates[as_of_dates <= cutoff]
      final_part <- truth |> dplyr::filter(date <= as.Date(reference_date) - 7)
      if (length(avail) == 0) return(final_part)
      snap <- vint |> dplyr::filter(as_of == max(avail)) |> dplyr::select(date, target_group, value)
      # Snapshots only hold recent history (stored from Aug 2022, and the
      # first COVID snapshot has just 2 weeks), so fill each group's earlier
      # weeks with final data: older values have long since stopped changing.
      snap_start <- snap |> dplyr::group_by(target_group) |>
        dplyr::summarise(first_snap = min(date), .groups = "drop")
      older <- final_part |>
        dplyr::inner_join(snap_start, by = "target_group") |>
        dplyr::filter(date < first_snap) |>
        dplyr::select(date, target_group, value)
      dplyr::bind_rows(older, snap, final_part |> dplyr::filter(target_group %in% no_vintage_groups)) |>
        dplyr::arrange(target_group, date)
    }
  }

  refs <- job$ref_dates[[1]]
  refs <- refs[refs <= max(truth$date)]
  refs <- refs[seq(1, length(refs), by = every)]
  if (pilot) refs <- refs[unique(round(c(0.3, 0.8) * length(refs)))]

  settings <- retrospective_default_settings(has_population = FALSE)
  runners <- retrospective_model_runners(settings)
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

  log("start", job$job_id, "groups:", length(groups), "dates:", length(refs))
  t0 <- Sys.time()
  res <- run_retrospective_forecasts(
    data = truth,
    reference_dates = refs,
    models = models,
    horizon = horizon,
    seasonality = job$seasonality,
    quantiles_needed = quantiles,
    output_dir = file.path(job_dir, "retro"),
    runners = runners,
    reference_model = "Regular Baseline",
    # Same members as the app's "Generate forecast" ensemble: the standard
    # non-baseline models (development models are scored but not ensembled).
    ensemble_models = c("INFLAenza", "Copycat", "flexGBQR", "STArima"),
    auto_ensemble = FALSE,
    data_to_drop = job$data_to_drop,
    training_data_fn = training_data_fn,
    progress_callback = function(i, n, d) log("date", i, "of", n, format(d))
  )
  elapsed <- as.numeric(Sys.time() - t0, units = "secs")
  log("finished in", round(elapsed), "seconds; failures:", nrow(res$failures))

  forecasts <- res$forecasts
  saveRDS(forecasts, file.path(job_dir, "forecasts.rds"))
  saveRDS(res$failures, file.path(job_dir, "failures.rds"))
  saveRDS(dplyr::bind_rows(timing), file.path(job_dir, "timing.rds"))
  summary <- list(job = job |> dplyr::select(-ref_dates), n_dates = length(refs),
                  elapsed = elapsed, n_failures = nrow(res$failures))
  saveRDS(summary, file.path(job_dir, "summary.rds"))
  unlink(file.path(job_dir, "retro"), recursive = TRUE)
  unlink(file.path(job_dir, "retro.zip"))
  file.create(done_flag)
  summary
}

# Main ==========================================================================

jobs <- build_jobs()
if (!is.null(ONLY)) jobs <- jobs |> dplyr::filter(grepl(ONLY, job_id))
jobs <- jobs |> dplyr::mutate(n_groups = lengths(groups), n_dates = ceiling(lengths(ref_dates) / EVERY))

if (PLAN) {
  print(jobs |> dplyr::select(job_id, geography, n_groups, n_dates, seasonality, data_to_drop), n = Inf)
  cat(sprintf("\n%d jobs, %d forecast dates in total, %d models\n", nrow(jobs), sum(jobs$n_dates), length(MODELS)))
  quit(status = 0)
}

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
info_path <- file.path(OUT_DIR, "run_info.rds")
# A partial rerun (--only) keeps the original run's full job list.
if (is.null(ONLY) || !file.exists(info_path)) {
  all_jobs <- build_jobs() |>
    dplyr::mutate(n_groups = lengths(groups), n_dates = ceiling(lengths(ref_dates) / EVERY))
  saveRDS(list(models = MODELS, horizon = HORIZON, quantiles = QUANTILES, every = EVERY,
               pilot = PILOT, started = Sys.time(), jobs = all_jobs,
               git = system("git rev-parse HEAD", intern = TRUE)),
          info_path)
}

# Biggest jobs first so the long ones are not left until the end.
jobs <- jobs |> dplyr::arrange(dplyr::desc(n_groups * n_dates))
cat(sprintf("Running %d jobs on %d workers -> %s\n", nrow(jobs), WORKERS, OUT_DIR))

Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1")
cl <- parallel::makePSOCKcluster(min(WORKERS, nrow(jobs)))
on.exit(parallel::stopCluster(cl), add = TRUE)
parallel::clusterExport(cl, c("load_app_code", "run_job", "ROOT", "OUT_DIR", "MODELS", "HORIZON", "QUANTILES", "EVERY", "PILOT"))
results <- parallel::clusterApplyLB(cl, split(jobs, seq_len(nrow(jobs))), function(job) {
  tryCatch(
    run_job(job, ROOT, OUT_DIR, MODELS, HORIZON, QUANTILES, EVERY, PILOT),
    error = function(e) {
      dir.create(file.path(OUT_DIR, job$job_id), recursive = TRUE, showWarnings = FALSE)
      writeLines(conditionMessage(e), file.path(OUT_DIR, job$job_id, "ERROR.txt"))
      list(job = job, error = conditionMessage(e))
    }
  )
})
# ROOT/OUT_DIR etc. are captured in the closure's environment above.
errs <- purrr::keep(results, ~ !is.null(.x$error))
cat(sprintf("Done: %d jobs, %d job-level errors\n", length(results), length(errs)))
for (e in errs) cat(" -", e$job$job_id, ":", e$error, "\n")
