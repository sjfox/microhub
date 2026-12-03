#!/usr/bin/env Rscript
# Score a validation run and write a self-contained HTML report ==================
#
#   Rscript validation/summarize.R [--run full]
#
# Reads validation/results/<run>/<job>/forecasts.rds, scores every forecast
# against the latest (final) data, and writes into validation/results/<run>/:
#   scores_by_model_location.csv   one row per job x location x model
#   scores_by_model_horizon.csv    one row per job x model x horizon
#   checks.csv                     pass / warn / fail checks per job x model
#   report.html                    the summary to read

suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tidyr); library(purrr); library(tibble)
  library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
RUN <- if ("--run" %in% args) args[[match("--run", args) + 1]] else "full"
ROOT <- normalizePath(".")
OUT <- file.path(ROOT, "validation", "results", RUN)
DATA_DIR <- file.path(ROOT, "validation", "data")
stopifnot(dir.exists(OUT))
info <- readRDS(file.path(OUT, "run_info.rds"))

job_dirs <- list.dirs(OUT, recursive = FALSE)
job_dirs <- job_dirs[file.exists(file.path(job_dirs, "summary.rds"))]
if (length(job_dirs) == 0) stop("No finished jobs in ", OUT)

summaries <- map(job_dirs, ~ readRDS(file.path(.x, "summary.rds")))
jobs <- map_dfr(summaries, function(s) {
  tibble(job_id = s$job$job_id, source = s$job$source, disease = s$job$disease,
         geography = s$job$geography, data_file = s$job$data_file,
         n_dates = s$n_dates, minutes = s$elapsed / 60, n_failures = s$n_failures)
})
unfinished <- setdiff(info$jobs$job_id, jobs$job_id)

read_job <- function(file, job_id) {
  p <- file.path(OUT, job_id, file)
  if (!file.exists(p)) return(NULL)
  x <- readRDS(p)
  if (is.null(x) || nrow(x) == 0) return(NULL)
  mutate(x, job_id = job_id)
}
# Spline Copycat (legacy) is no longer validated; older runs that include it
# are summarised without it.
retired_models <- c("Spline Copycat")
forecasts <- map_dfr(jobs$job_id, ~ read_job("forecasts.rds", .x)) |> filter(!model %in% retired_models)
failures <- map_dfr(jobs$job_id, ~ read_job("failures.rds", .x))
if (nrow(failures) > 0) failures <- filter(failures, !model %in% retired_models)
timing <- map_dfr(jobs$job_id, ~ read_job("timing.rds", .x))

truth <- jobs |> distinct(job_id, data_file) |>
  mutate(data = map(data_file, ~ read_csv(file.path(DATA_DIR, .x), show_col_types = FALSE) |>
                      mutate(date = as.Date(date), target_group = as.character(target_group)))) |>
  select(job_id, data) |> unnest(data) |>
  transmute(job_id, target_group, target_end_date = date, observed = value)

# Scoring ========================================================================

wis_one <- function(y, q, tau) {
  # Weighted interval score from quantiles = mean pinball loss x 2
  # (identical to WIS for a symmetric set of quantile levels incl. the median).
  2 * mean(ifelse(y < q, (1 - tau) * (q - y), tau * (y - q)))
}

score_rows <- function(fc, truth, shift_weeks = 0L) {
  fc |>
    filter(output_type == "quantile") |>
    mutate(tau = as.numeric(output_type_id),
           target_end_date = as.Date(target_end_date) + 7L * shift_weeks) |>
    inner_join(truth, by = c("job_id", "target_group", "target_end_date")) |>
    group_by(job_id, model, reference_date, horizon, target_group, target_end_date, observed) |>
    summarise(
      wis = wis_one(observed[1], value, tau),
      log_wis = wis_one(log1p(observed[1]), log1p(pmax(value, 0)), tau),
      q025 = value[which.min(abs(tau - 0.025))], q975 = value[which.min(abs(tau - 0.975))],
      q25 = value[which.min(abs(tau - 0.25))], q75 = value[which.min(abs(tau - 0.75))],
      median = value[which.min(abs(tau - 0.5))],
      n_q = n(), monotone = !is.unsorted(value[order(tau)]), negative = any(value < 0),
      .groups = "drop"
    ) |>
    mutate(cov50 = observed >= q25 & observed <= q75,
           cov95 = observed >= q025 & observed <= q975)
}

# Invalid values (missing/infinite) are counted, then left out of scoring.
invalid_values <- forecasts |>
  group_by(job_id, model) |>
  summarise(pct_invalid_values = mean(!is.finite(value)), .groups = "drop")
forecasts <- forecasts |>
  group_by(job_id, model, reference_date, target_group) |>
  filter(all(is.finite(value))) |>
  ungroup()

cat("Scoring", nrow(forecasts), "forecast rows...\n")
scores <- score_rows(forecasts, truth) |>
  filter(horizon >= 0)

# Relative WIS: each model vs the Regular Baseline on the same targets.
base <- scores |> filter(model == "Regular Baseline") |>
  select(job_id, reference_date, horizon, target_group, base_wis = wis, base_log_wis = log_wis)
scored <- scores |> inner_join(base, by = c("job_id", "reference_date", "horizon", "target_group"))

summarise_scores <- function(df, ...) {
  df |>
    group_by(...) |>
    summarise(n = n(), mean_wis = mean(wis), rel_wis = sum(wis) / sum(base_wis),
              rel_log_wis = sum(log_wis) / sum(base_log_wis),
              cov50 = mean(cov50), cov95 = mean(cov95), .groups = "drop")
}

by_loc <- summarise_scores(scored, job_id, target_group, model) |>
  left_join(jobs |> select(job_id, source, disease, geography), by = "job_id")
by_job <- summarise_scores(scored, job_id, model) |>
  left_join(jobs |> select(job_id, source, disease, geography), by = "job_id")
by_h <- summarise_scores(scored, job_id, model, horizon) |>
  left_join(jobs |> select(job_id, source, disease), by = "job_id")
by_dataset <- summarise_scores(scored |> left_join(jobs |> select(job_id, source, disease), by = "job_id"),
                               source, disease, model)
overall <- summarise_scores(scored, model)

# Date labels: every forecast's target week must equal reference date + horizon
# weeks, with horizons 0-3 present. (An empirical "shift by a week" test is
# not used: it always favours persistence-like forecasts, so it cannot tell a
# mislabelled model apart from a cautious one. The FourCAT off-by-one bug is
# covered by tests/testthat/test-release-fixes.R instead.)
align <- forecasts |>
  distinct(job_id, model, reference_date, horizon, target_end_date) |>
  group_by(job_id, model) |>
  summarise(pct_bad_dates = mean(as.Date(target_end_date) != as.Date(reference_date) + 7L * horizon),
            horizons_ok = all(0:3 %in% horizon), .groups = "drop")

# Expected forecast count vs produced, by model.
expected <- jobs |>
  mutate(n_groups = map_int(job_id, ~ length(info$jobs$groups[[match(.x, info$jobs$job_id)]]))) |>
  select(job_id, n_dates, n_groups)
produced <- forecasts |> distinct(job_id, model, reference_date) |> count(job_id, model, name = "dates_ok")
completeness <- tidyr::expand_grid(job_id = jobs$job_id, model = unique(forecasts$model)) |>
  left_join(produced, by = c("job_id", "model")) |>
  left_join(expected, by = "job_id") |>
  mutate(dates_ok = coalesce(dates_ok, 0L), completeness = dates_ok / n_dates)

validity <- scores |>
  group_by(job_id, model) |>
  summarise(pct_bad_quantile_count = mean(n_q != length(info$quantiles)),
            pct_not_monotone = mean(!monotone), pct_negative = mean(negative), .groups = "drop")

# Checks =========================================================================

flag <- function(ok, warn) ifelse(ok, "pass", ifelse(warn, "warn", "FAIL"))
checks <- by_job |>
  select(job_id, source, disease, geography, model, rel_wis, cov50, cov95) |>
  left_join(completeness |> select(job_id, model, completeness), by = c("job_id", "model")) |>
  left_join(validity, by = c("job_id", "model")) |>
  left_join(invalid_values, by = c("job_id", "model")) |>
  left_join(align, by = c("job_id", "model")) |>
  mutate(
    is_baseline = grepl("Baseline", model),
    runs = flag(completeness >= 0.95, completeness >= 0.8),
    valid_output = flag(pct_not_monotone == 0 & pct_negative == 0 & pct_bad_quantile_count == 0 &
                          coalesce(pct_invalid_values, 0) == 0,
                        pct_not_monotone < 0.01 & coalesce(pct_invalid_values, 0) < 0.01),
    dates_labelled = flag(pct_bad_dates == 0 & horizons_ok, FALSE),
    beats_baseline = ifelse(is_baseline, "n/a", flag(rel_wis <= 1, rel_wis <= 1.1)),
    coverage95 = flag(cov95 >= 0.80 & cov95 <= 0.99, cov95 >= 0.65),
    coverage50 = flag(cov50 >= 0.35 & cov50 <= 0.65, cov50 >= 0.2 & cov50 <= 0.8)
  )

ens_check <- by_job |>
  filter(!grepl("Baseline", model)) |>
  group_by(job_id) |>
  summarise(ensemble_rel_wis = rel_wis[model == "Ensemble"][1],
            member_median_rel_wis = median(rel_wis[model != "Ensemble"], na.rm = TRUE),
            best_member = model[model != "Ensemble"][which.min(rel_wis[model != "Ensemble"])],
            best_member_rel_wis = min(rel_wis[model != "Ensemble"], na.rm = TRUE), .groups = "drop") |>
  mutate(ensemble_ok = flag(ensemble_rel_wis < 1 & ensemble_rel_wis <= member_median_rel_wis,
                            ensemble_rel_wis <= 1.05)) |>
  left_join(jobs |> select(job_id, source, disease, geography), by = "job_id")

write_csv(by_loc, file.path(OUT, "scores_by_model_location.csv"))
write_csv(by_job, file.path(OUT, "scores_by_model_job.csv"))
write_csv(by_h, file.path(OUT, "scores_by_model_horizon.csv"))
write_csv(checks, file.path(OUT, "checks.csv"))
write_csv(ens_check, file.path(OUT, "ensemble_check.csv"))
write_csv(failures, file.path(OUT, "model_failures.csv"))

# Report ==========================================================================

esc <- function(x) { x <- gsub("&", "&amp;", x); x <- gsub("<", "&lt;", x); gsub(">", "&gt;", x) }
html_table <- function(df, digits = 2, cls = "") {
  df <- mutate(df, across(where(is.numeric), ~ formatC(.x, format = "f", digits = digits)))
  head <- paste0("<tr>", paste0("<th>", esc(names(df)), "</th>", collapse = ""), "</tr>")
  body <- apply(df, 1, function(r) {
    paste0("<tr>", paste0("<td class='", ifelse(r %in% c("FAIL"), "fail", ifelse(r %in% c("warn"), "warn", ifelse(r %in% c("pass"), "pass", ""))), "'>", esc(r), "</td>", collapse = ""), "</tr>")
  })
  paste0("<div class='tw'><table class='", cls, "'>", head, paste(body, collapse = ""), "</table></div>")
}
plot_png <- function(p, w = 10, h = 6) {
  f <- tempfile(fileext = ".png")
  ggsave(f, p, width = w, height = h, dpi = 110, bg = "white")
  paste0("<img src='data:image/png;base64,", base64enc_file(f), "' />")
}
base64enc_file <- function(f) {
  raw <- readBin(f, "raw", file.info(f)$size)
  if (requireNamespace("base64enc", quietly = TRUE)) return(base64enc::base64encode(raw))
  jsonlite::base64_enc(raw)
}

model_order <- c("Ensemble", "INFLAenza", "Copycat", "flexGBQR", "STArima",
                 "FourCAT", "Seasonal Baseline", "Optimal Baseline", "Regular Baseline")
mo <- function(x) factor(x, levels = unique(c(model_order, sort(unique(x)))))

heat <- by_job |>
  mutate(model = mo(model), label = paste0(source, " ", disease, " - ", geography)) |>
  ggplot(aes(model, label, fill = pmin(rel_wis, 2))) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", rel_wis)), size = 2.6) +
  scale_fill_gradient2(low = "#2c7bb6", mid = "white", high = "#d7191c", midpoint = 1,
                       limits = c(0.3, 2), name = "WIS vs\nbaseline") +
  labs(x = NULL, y = NULL, title = "Relative WIS by dataset (below 1 = better than the Regular Baseline)") +
  theme_minimal(base_size = 10) + theme(axis.text.x = element_text(angle = 35, hjust = 1))

cov_plot <- by_job |>
  filter(model != "Ensemble" | TRUE) |>
  mutate(model = mo(model)) |>
  ggplot(aes(cov95, model)) +
  annotate("rect", xmin = 0.8, xmax = 0.99, ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "darkgreen") +
  geom_vline(xintercept = 0.95, linetype = 2) +
  geom_jitter(height = 0.15, width = 0, alpha = 0.6, aes(color = source)) +
  labs(x = "95% interval coverage (shaded = acceptable)", y = NULL, color = NULL,
       title = "How often the truth fell inside each model's 95% interval") +
  theme_minimal(base_size = 10)

hz_plot <- by_h |>
  group_by(source, disease, model, horizon) |>
  summarise(rel_wis = sum(mean_wis * n * rel_wis) / sum(mean_wis * n), .groups = "drop") |>
  mutate(model = mo(model)) |>
  ggplot(aes(horizon, rel_wis, color = model)) + geom_line() + geom_point() +
  geom_hline(yintercept = 1, linetype = 2) +
  facet_wrap(~ paste(source, disease), scales = "free_y") +
  labs(y = "WIS vs baseline", x = "Weeks ahead (0 = current week)", title = "Accuracy by forecast horizon") +
  theme_minimal(base_size = 10)

check_cols <- c("runs", "valid_output", "dates_labelled", "beats_baseline", "coverage95", "coverage50")
check_summary <- checks |>
  pivot_longer(all_of(check_cols), names_to = "check", values_to = "result") |>
  count(model, check, result) |>
  pivot_wider(names_from = result, values_from = n, values_fill = 0) |>
  arrange(mo(model), check)
for (k in c("pass", "warn", "FAIL", "n/a")) if (!k %in% names(check_summary)) check_summary[[k]] <- 0L
check_summary <- select(check_summary, model, check, pass, warn, FAIL)

problem_rows <- checks |>
  filter(if_any(all_of(check_cols), ~ .x == "FAIL")) |>
  select(job_id, model, rel_wis, cov95, completeness, all_of(check_cols)) |>
  arrange(mo(model), job_id)

fail_summary <- if (nrow(failures) > 0) {
  failures |> mutate(message = substr(gsub("\\s+", " ", message), 1, 140)) |>
    count(model, message, sort = TRUE) |> head(30)
} else tibble(model = character(), message = character(), n = integer())

time_summary <- if (nrow(timing) > 0) timing |> group_by(model_id) |>
  summarise(fits = n(), median_seconds = median(seconds), total_hours = sum(seconds) / 3600, .groups = "drop") |>
  arrange(desc(total_hours)) else tibble()

overall_tbl <- overall |> arrange(rel_wis) |> transmute(model, forecasts_scored = n, rel_wis, rel_log_wis, cov50, cov95)
ds_tbl <- by_dataset |> select(source, disease, model, rel_wis, cov50, cov95) |>
  pivot_wider(id_cols = c(source, disease), names_from = model, values_from = rel_wis)

css <- "body{font-family:-apple-system,Segoe UI,Helvetica,Arial,sans-serif;margin:24px auto;max-width:1150px;padding:0 16px;color:#222;background:#fff}
h1{font-size:26px}h2{margin-top:36px;border-bottom:1px solid #ddd;padding-bottom:4px}
table{border-collapse:collapse;font-size:12.5px;margin:8px 0}td,th{border:1px solid #ddd;padding:3px 7px;text-align:right}
th{background:#f3f4f6}td:first-child,th:first-child{text-align:left}.tw{overflow-x:auto}
td.pass{background:#e7f5e9}td.warn{background:#fff6d6}td.fail{background:#fde2e1;font-weight:600}
img{max-width:100%}.note{color:#555;font-size:14px}"

html <- paste0(
  "<!doctype html><html><head><meta charset='utf-8'><meta name='viewport' content='width=device-width,initial-scale=1'>",
  "<title>MicroHub model validation</title><style>", css, "</style></head><body>",
  "<h1>MicroHub model validation: ", esc(RUN), "</h1>",
  "<p class='note'>Code version ", esc(substr(info$git, 1, 10)), " &middot; started ", esc(format(info$started)),
  " &middot; ", nrow(jobs), " of ", nrow(info$jobs), " jobs finished",
  if (length(unfinished)) paste0(" (not finished: ", esc(paste(unfinished, collapse = ", ")), ")") else "",
  " &middot; every ", info$every, " week(s) &middot; horizons 0-3 weeks.</p>",
  "<p class='note'><b>How to read this.</b> WIS (weighted interval score) measures forecast error, accounting for the whole forecast range; lower is better. ",
  "<b>Relative WIS</b> divides a model's total WIS by the Regular Baseline's on the same forecasts: below 1 means the model beat the simple ",
  "&ldquo;next week looks like this week&rdquo; forecast. <b>Coverage</b> is how often the truth landed inside the 50% and 95% ranges; ",
  "ideal values are 0.50 and 0.95. All forecasts are scored against the latest available data. US forecasts were trained on the data as published at the time (hub snapshots); ",
  "WHO forecasts drop the most recent week to mimic reporting delay.</p>",
  "<h2>1. Overall</h2>", html_table(overall_tbl),
  "<h2>2. Release checks (count of datasets per result)</h2>",
  "<p class='note'>runs: forecasts produced for at least 95% of dates. valid_output: all quantiles present, finite, increasing, non-negative. dates_labelled: every target week equals the reference date plus the horizon, and horizons 0-3 are all present. beats_baseline: relative WIS at most 1 (warn up to 1.1). coverage95: 0.80-0.99. coverage50: 0.35-0.65.</p>",
  html_table(check_summary, 0),
  "<h3>Ensemble</h3><p class='note'>The ensemble should beat the baseline and do at least as well as the typical member.</p>",
  html_table(ens_check |> select(job_id, ensemble_rel_wis, member_median_rel_wis, best_member, best_member_rel_wis, ensemble_ok)),
  "<h2>3. Relative WIS by data source and disease</h2>", html_table(ds_tbl),
  plot_png(heat, 11, max(5, 0.22 * nrow(jobs) + 2)),
  plot_png(hz_plot, 11, 6),
  plot_png(cov_plot, 10, 5),
  "<h2>4. Failed checks</h2>", if (nrow(problem_rows)) html_table(problem_rows) else "<p>None.</p>",
  "<h2>5. Model errors</h2>", if (nrow(fail_summary)) html_table(fail_summary, 0) else "<p>No model errors.</p>",
  "<h2>6. Run time</h2>", if (nrow(time_summary)) html_table(time_summary) else "",
  "<h2>7. Scores by location</h2><p class='note'>Also in scores_by_model_location.csv.</p>",
  html_table(by_loc |> select(job_id, target_group, model, n, rel_wis, cov50, cov95) |> arrange(job_id, target_group, mo(model))),
  "</body></html>"
)
writeLines(html, file.path(OUT, "report.html"))
cat("Wrote", file.path(OUT, "report.html"), "\n")
