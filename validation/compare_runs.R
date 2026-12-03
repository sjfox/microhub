#!/usr/bin/env Rscript
# Compare two validation runs model by model ===================================
#
#   Rscript validation/compare_runs.R --a all_history --b from_2022
#
# Scores both runs against the same (full, final) data, on the targets both
# runs forecast, and writes validation/results/compare_<a>_vs_<b>/:
#   by_job_model.csv   one row per job x model
#   by_model.csv       one row per model, across jobs
#
# wis_ratio = WIS in run b / WIS in run a on identical targets (below 1: run b
# was more accurate). rel_wis_a / rel_wis_b are each run's WIS relative to its
# own Regular Baseline; cov95 / cov50 are interval coverage.

suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tidyr); library(purrr)
})

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(flag, default = NULL) {
  i <- match(flag, args)
  if (is.na(i) || i == length(args)) default else args[[i + 1]]
}
RUN_A <- arg_value("--a", "all_history")
RUN_B <- arg_value("--b", "from_2022")
ROOT <- normalizePath(".")
RES <- file.path(ROOT, "validation", "results")
DATA_DIR <- file.path(ROOT, "validation", "data")
OUT <- file.path(RES, paste0("compare_", RUN_A, "_vs_", RUN_B))
stopifnot(dir.exists(file.path(RES, RUN_A)), dir.exists(file.path(RES, RUN_B)))

read_run <- function(run) {
  dirs <- list.dirs(file.path(RES, run), recursive = FALSE)
  dirs <- dirs[file.exists(file.path(dirs, "DONE"))]
  map_dfr(dirs, function(d) {
    s <- readRDS(file.path(d, "summary.rds"))
    readRDS(file.path(d, "forecasts.rds")) |>
      mutate(job_id = s$job$job_id, data_file = s$job$data_file)
  })
}

wis_one <- function(y, q, tau) 2 * mean(ifelse(y < q, (1 - tau) * (q - y), tau * (y - q)))

score <- function(fc, truth) {
  fc |>
    filter(output_type == "quantile", horizon >= 0) |>
    mutate(tau = as.numeric(output_type_id), target_end_date = as.Date(target_end_date)) |>
    group_by(job_id, model, reference_date, horizon, target_group) |>
    filter(all(is.finite(value))) |>
    ungroup() |>
    inner_join(truth, by = c("job_id", "target_group", "target_end_date")) |>
    group_by(job_id, model, reference_date, horizon, target_group, observed) |>
    summarise(
      wis = wis_one(observed[1], value, tau),
      q025 = value[which.min(abs(tau - 0.025))], q975 = value[which.min(abs(tau - 0.975))],
      q25 = value[which.min(abs(tau - 0.25))], q75 = value[which.min(abs(tau - 0.75))],
      .groups = "drop"
    ) |>
    mutate(cov95 = observed >= q025 & observed <= q975, cov50 = observed >= q25 & observed <= q75)
}

cat("Reading", RUN_A, "and", RUN_B, "...\n")
fa <- read_run(RUN_A)
fb <- read_run(RUN_B)
jobs <- intersect(unique(fa$job_id), unique(fb$job_id))
if (length(jobs) == 0) stop("The two runs have no finished jobs in common.")
fa <- filter(fa, job_id %in% jobs)
fb <- filter(fb, job_id %in% jobs)

truth <- distinct(fa, job_id, data_file) |>
  mutate(data = map(data_file, ~ read_csv(file.path(DATA_DIR, .x), show_col_types = FALSE) |>
                      mutate(date = as.Date(date), target_group = as.character(target_group)))) |>
  select(job_id, data) |> unnest(data) |>
  transmute(job_id, target_group, target_end_date = date, observed = value)

cat("Scoring...\n")
keys <- c("job_id", "model", "reference_date", "horizon", "target_group")
sa <- score(fa, truth)
sb <- score(fb, truth)
# Only targets both runs forecast, and that the Regular Baseline forecast in both.
both <- inner_join(sa, sb, by = c(keys, "observed"), suffix = c("_a", "_b"))
base <- both |> filter(model == "Regular Baseline") |>
  select(job_id, reference_date, horizon, target_group, base_a = wis_a, base_b = wis_b)
both <- inner_join(both, base, by = c("job_id", "reference_date", "horizon", "target_group"))

by_job <- both |>
  group_by(job_id, model) |>
  summarise(
    n = n(),
    wis_ratio = sum(wis_b) / sum(wis_a),
    rel_wis_a = sum(wis_a) / sum(base_a), rel_wis_b = sum(wis_b) / sum(base_b),
    cov95_a = mean(cov95_a), cov95_b = mean(cov95_b),
    cov50_a = mean(cov50_a), cov50_b = mean(cov50_b),
    .groups = "drop"
  )

by_model <- by_job |>
  group_by(model) |>
  summarise(
    jobs = n(),
    gm_wis_ratio = exp(mean(log(wis_ratio))),
    jobs_better_b = sum(wis_ratio < 0.97), jobs_worse_b = sum(wis_ratio > 1.03),
    best_ratio = min(wis_ratio), worst_ratio = max(wis_ratio),
    gm_rel_wis_a = exp(mean(log(rel_wis_a))), gm_rel_wis_b = exp(mean(log(rel_wis_b))),
    worst_rel_wis_a = max(rel_wis_a), worst_rel_wis_b = max(rel_wis_b),
    cov95_a = mean(cov95_a), cov95_b = mean(cov95_b),
    .groups = "drop"
  ) |>
  arrange(gm_wis_ratio)

dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
write_csv(by_job, file.path(OUT, "by_job_model.csv"))
write_csv(by_model, file.path(OUT, "by_model.csv"))

options(width = 250, pillar.width = 250)
r <- function(x, d = 2) round(x, d)
cat(sprintf("\n%s (a) vs %s (b): %d jobs in common\n", RUN_A, RUN_B, length(jobs)))
cat("\nWIS ratio b / a by job (below 1: run b more accurate)\n")
print(by_job |> select(job_id, model, wis_ratio) |> mutate(wis_ratio = r(wis_ratio)) |>
        pivot_wider(names_from = model, values_from = wis_ratio) |> as.data.frame())
cat("\nBy model (jobs better/worse: WIS ratio beyond +/-3%)\n")
print(by_model |> mutate(across(where(is.numeric) & !c(jobs, jobs_better_b, jobs_worse_b), r)) |> as.data.frame())
cat("\nWritten to", OUT, "\n")
