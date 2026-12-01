# Plot the validation data with the ensemble's 1-week-ahead forecasts.
# Rscript validation/plot_series.R [--run full]  -> validation/results/<run>/plots/*.png
suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(readr); library(purrr)
})
DATA_DIR <- "validation/data"
args <- commandArgs(trailingOnly = TRUE)
RES_DIR <- file.path("validation/results", if ("--run" %in% args) args[[match("--run", args) + 1]] else "full")
OUT_DIR <- file.path(RES_DIR, "plots")
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

us_states <- c("US", "CA", "CO", "VT")
eval_start <- list(us = as.Date("2024-10-05"), us_rsv = as.Date("2025-10-04"), sh = as.Date("2025-03-30"), trop = as.Date("2025-03-02"), fra = as.Date("2024-10-06"))

ensemble_h1 <- function(job_id, groups) {
  readRDS(file.path(RES_DIR, job_id, "forecasts.rds")) |>
    filter(model == "Ensemble", horizon == 1, target_group %in% groups,
           output_type_id %in% c("0.025", "0.25", "0.5", "0.75", "0.975")) |>
    select(target_group, target_end_date, q = output_type_id, value) |>
    tidyr::pivot_wider(names_from = q, values_from = value)
}

panel <- function(final, fc, first = NULL, start, title) {
  final <- filter(final, date >= start - 7 * 52, date <= max(fc$target_end_date) + 14)
  p <- ggplot() +
    annotate("rect", xmin = start, xmax = max(fc$target_end_date), ymin = -Inf, ymax = Inf,
             fill = "grey92") +
    geom_ribbon(data = fc, aes(target_end_date, ymin = `0.025`, ymax = `0.975`), fill = "#9ecae1", alpha = 0.6) +
    geom_ribbon(data = fc, aes(target_end_date, ymin = `0.25`, ymax = `0.75`), fill = "#4292c6", alpha = 0.6) +
    geom_line(data = fc, aes(target_end_date, `0.5`), colour = "#08519c", linewidth = 0.4) +
    geom_line(data = final, aes(date, value), colour = "black", linewidth = 0.4) +
    geom_point(data = final, aes(date, value), size = 0.5)
  if (!is.null(first)) {
    first <- filter(first, date >= start, date <= max(fc$target_end_date))
    p <- p + geom_point(data = first, aes(date, value), colour = "#e6550d", size = 0.7, shape = 1)
  }
  p + labs(title = title, x = NULL, y = NULL) + theme_minimal(base_size = 9) +
    theme(plot.title = element_text(size = 9, face = "bold"))
}

save_grid <- function(plots, file, ncol, subtitle) {
  g <- patchwork::wrap_plots(plots, ncol = ncol) +
    patchwork::plot_annotation(
      subtitle = subtitle,
      caption = paste("Black: final data (scoring truth). Blue: ensemble forecast 1 week after the forecast date",
                      "(line = median, dark = 50%, light = 95% range). Grey: evaluation period."))
  ggsave(file.path(OUT_DIR, file), g, width = 3.2 * ncol, height = 2.3 * ceiling(length(plots) / ncol) + 0.8,
         dpi = 150, bg = "white")
}

# US: national plus a large, medium and small state per disease ---------------
us_plots <- list()
for (d in c("flu", "covid", "rsv")) {
  final <- read_csv(file.path(DATA_DIR, sprintf("us_%s_latest.csv", d)), show_col_types = FALSE)
  for (loc in us_states) {
    fc <- ensemble_h1(sprintf("us_%s", d), loc)
    us_plots[[paste(d, loc)]] <- panel(filter(final, target_group == loc), fc, NULL,
      if (d == "rsv") eval_start$us_rsv else eval_start$us, sprintf("US %s: %s", toupper(d), loc))
  }
}
save_grid(us_plots, "us_series.png", 4,
  "US weekly hospital admissions (final data): national and a large, medium and small state.")

# WHO --------------------------------------------------------------------------
who_plot <- function(prefix, iso, label) {
  final <- read_csv(file.path(DATA_DIR, sprintf("%s%s.csv", prefix, iso)), show_col_types = FALSE)
  job <- if (prefix == "who_") paste0("who_flu_", iso) else paste0("who_sari_", iso)
  fc <- ensemble_h1(job, unique(final$target_group))
  start <- if (iso == "FRA") eval_start$fra else if (iso %in% c("BRA", "COL", "PER", "SGP", "THA")) eval_start$trop else eval_start$sh
  panel(final, fc, NULL, start, paste(label, iso))
}
flunet <- c("ARG", "AUS", "CHL", "PRY", "URY", "ZAF", "BRA", "COL", "PER", "SGP", "THA", "FRA")
save_grid(map(flunet, ~ who_plot("who_", .x, "FluNet")), "who_flunet_series.png", 4,
  "WHO FluNet influenza positives (final data; no real-time versions exist).")
save_grid(map(c("ARG", "BRA", "CHL", "COL", "PRY", "ZAF"), ~ who_plot("who_sari_", .x, "SARI")),
  "who_sari_series.png", 3, "WHO FluID SARI cases (final data; no real-time versions exist).")
cat("Plots written to", OUT_DIR, "\n")
