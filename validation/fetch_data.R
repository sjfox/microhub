#!/usr/bin/env Rscript
# Download and tidy datasets for the forecast-model validation suite.
#
# Usage (from the repo root or anywhere):
#   Rscript validation/fetch_data.R            # use cached raw files when present
#   Rscript validation/fetch_data.R --refresh  # force re-download of every raw file
#
# Raw downloads are cached in validation/data/raw/ (git-ignored).
# Tidy outputs go to validation/data/. App-format files have columns
# date (week-ending Date), target_group (character), value (numeric).
# See validation/data/README.md for sources and caveats.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(nanoparquet)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
refresh <- "--refresh" %in% args

# Locate validation/ relative to this script so it runs from any cwd.
script_dir <- local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f) == 1) dirname(normalizePath(f)) else "validation"
})
data_dir <- file.path(script_dir, "data")
raw_dir <- file.path(data_dir, "raw")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

options(timeout = max(1800, getOption("timeout")))

# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------

msg <- function(...) cat(sprintf(...), "\n", sep = "")

# Build "base?k1=v1&k2=v2" with values percent-encoded (keys such as $filter
# are kept literal).
build_url <- function(base, params) {
  q <- paste0(names(params), "=",
              vapply(params, utils::URLencode, character(1), reserved = TRUE),
              collapse = "&")
  paste0(base, "?", q)
}

# Download url to raw/<name> unless cached (or --refresh). Atomic via temp file.
fetch <- function(url, name) {
  dest <- file.path(raw_dir, name)
  if (file.exists(dest) && file.size(dest) > 0 && !refresh) {
    msg("  cached   %s", name)
    return(dest)
  }
  msg("  download %s", name)
  tmp <- paste0(dest, ".part")
  ok <- tryCatch({
    utils::download.file(url, tmp, mode = "wb", quiet = TRUE)
    TRUE
  }, error = function(e) {
    msg("  ERROR downloading %s: %s", name, conditionMessage(e))
    FALSE
  })
  if (!ok || !file.exists(tmp) || file.size(tmp) == 0) {
    unlink(tmp)
    stop("download failed: ", url)
  }
  file.rename(tmp, dest)
  dest
}

# Fail loudly on duplicated keys or negative values in a tidy table.
check_tidy <- function(df, keys, label) {
  dups <- df |> count(across(all_of(keys))) |> filter(n > 1) |> nrow()
  negs <- sum(df$value < 0, na.rm = TRUE)
  nas <- sum(is.na(df$value))
  if (dups > 0) stop(label, ": ", dups, " duplicated ", paste(keys, collapse = "x"), " rows")
  if (negs > 0) stop(label, ": ", negs, " negative values")
  if (nas > 0) stop(label, ": ", nas, " NA values")
  invisible(df)
}

# Fill internal gaps of <= max_gap weeks by linear interpolation (rounded).
# Longer gaps stay absent (no rows). Returns list(data, gaps) where gaps
# describes every remaining internal gap.
fill_short_gaps <- function(dates, values, max_gap = 4) {
  o <- order(dates)
  dates <- dates[o]
  values <- values[o]
  grid <- seq(min(dates), max(dates), by = 7)
  v <- values[match(grid, dates)]
  miss <- is.na(v)
  r <- rle(miss)
  ends <- cumsum(r$lengths)
  starts <- ends - r$lengths + 1
  fill <- logical(length(v))
  gaps <- data.frame(gap_start = as.Date(character()), gap_end = as.Date(character()),
                     weeks = integer())
  for (i in which(r$values)) {
    if (r$lengths[i] <= max_gap) {
      fill[starts[i]:ends[i]] <- TRUE
    } else {
      gaps <- rbind(gaps, data.frame(gap_start = grid[starts[i]], gap_end = grid[ends[i]],
                                     weeks = r$lengths[i]))
    }
  }
  if (any(fill)) {
    interp <- stats::approx(as.numeric(grid[!miss]), v[!miss],
                            xout = as.numeric(grid[fill]))$y
    v[fill] <- round(interp)
  }
  keep <- !is.na(v)
  list(data = data.frame(date = grid[keep], value = v[keep]),
       gaps = gaps,
       n_interpolated = sum(fill))
}

summary_out <- list(download_date = as.character(Sys.Date()))

# ---------------------------------------------------------------------------
# A) US hospital admissions (hub target data with vintages + NHSN territories)
# ---------------------------------------------------------------------------

fips <- c(
  US = "US", "01" = "AL", "02" = "AK", "04" = "AZ", "05" = "AR", "06" = "CA",
  "08" = "CO", "09" = "CT", "10" = "DE", "11" = "DC", "12" = "FL", "13" = "GA",
  "15" = "HI", "16" = "ID", "17" = "IL", "18" = "IN", "19" = "IA", "20" = "KS",
  "21" = "KY", "22" = "LA", "23" = "ME", "24" = "MD", "25" = "MA", "26" = "MI",
  "27" = "MN", "28" = "MS", "29" = "MO", "30" = "MT", "31" = "NE", "32" = "NV",
  "33" = "NH", "34" = "NJ", "35" = "NM", "36" = "NY", "37" = "NC", "38" = "ND",
  "39" = "OH", "40" = "OK", "41" = "OR", "42" = "PA", "44" = "RI", "45" = "SC",
  "46" = "SD", "47" = "TN", "48" = "TX", "49" = "UT", "50" = "VT", "51" = "VA",
  "53" = "WA", "54" = "WV", "55" = "WI", "56" = "WY", "72" = "PR"
)

hubs <- list(
  flu = list(url = "https://raw.githubusercontent.com/cdcepi/FluSight-forecast-hub/main/target-data/time-series.csv",
             file = "flusight_time-series.csv", target = "wk inc flu hosp",
             nhsn_col = "totalconfflunewadm"),
  covid = list(url = "https://raw.githubusercontent.com/CDCgov/covid19-forecast-hub/main/target-data/time-series.parquet",
               file = "covid_time-series.parquet", target = "wk inc covid hosp",
               nhsn_col = "totalconfc19newadm"),
  rsv = list(url = "https://raw.githubusercontent.com/CDCgov/rsv-forecast-hub/main/target-data/time-series.parquet",
             file = "rsv_time-series.parquet", target = "wk inc rsv hosp",
             nhsn_col = "totalconfrsvnewadm")
)

vintage_start <- as.Date("2022-08-01")

msg("== A) US hospital admissions")
nhsn_url <- build_url("https://data.cdc.gov/resource/ua7e-t2fy.csv", c(
  "$limit" = "50000",
  "$select" = "weekendingdate,jurisdiction,totalconfflunewadm,totalconfc19newadm,totalconfrsvnewadm",
  "$where" = "jurisdiction in('GU','VI','AS','MP')"
))
nhsn_path <- fetch(nhsn_url, "nhsn_territories.csv")
nhsn <- read_csv(nhsn_path, col_types = cols(.default = col_character()), progress = FALSE) |>
  mutate(date = as.Date(substr(weekendingdate, 1, 10)))

read_hub <- function(path) {
  if (grepl("\\.parquet$", path)) {
    df <- as.data.frame(nanoparquet::read_parquet(path))
  } else {
    df <- read_csv(path, col_types = cols(.default = col_character()), progress = FALSE)
  }
  df |>
    transmute(as_of = as.Date(as.character(as_of)),
              target = as.character(target),
              date = as.Date(as.character(target_end_date)),
              location = as.character(location),
              value = as.numeric(observation))
}

us_summary <- list()
for (d in names(hubs)) {
  h <- hubs[[d]]
  msg("-- %s", d)
  raw <- read_hub(fetch(h$url, h$file)) |> filter(target == h$target)
  # Location codes may come through without zero padding.
  raw <- raw |> mutate(location = ifelse(grepl("^[0-9]$", location),
                                         paste0("0", location), location))
  unmapped <- setdiff(unique(raw$location), names(fips))
  if (length(unmapped)) msg("  dropping unmapped locations: %s", paste(unmapped, collapse = ", "))
  hub <- raw |>
    filter(location %in% names(fips), !is.na(value), !is.na(date), !is.na(as_of)) |>
    mutate(target_group = unname(fips[location])) |>
    select(as_of, date, target_group, value)

  vint <- hub |> filter(date >= vintage_start) |> arrange(as_of, target_group, date)
  check_tidy(vint, c("as_of", "date", "target_group"), paste(d, "vintages"))
  write_csv(vint, file.path(data_dir, sprintf("us_%s_vintages.csv.gz", d)))

  latest_asof <- max(hub$as_of)
  latest_hub <- hub |> filter(as_of == latest_asof) |> select(date, target_group, value)
  terr <- nhsn |>
    transmute(date, target_group = jurisdiction, value = as.numeric(.data[[h$nhsn_col]])) |>
    filter(!is.na(value), !is.na(date))
  latest <- bind_rows(latest_hub, terr) |> arrange(target_group, date)
  check_tidy(latest, c("date", "target_group"), paste(d, "latest"))
  write_csv(latest, file.path(data_dir, sprintf("us_%s_latest.csv", d)))

  asofs <- sort(unique(hub$as_of))
  us_nat <- latest_hub |> filter(target_group == "US") |> arrange(date)
  first_nonzero <- us_nat$date[which(us_nat$value > 0)[1]]
  us_summary[[d]] <- list(
    as_of_min = as.character(min(asofs)), as_of_max = as.character(max(asofs)),
    n_as_of = length(asofs), vintage_rows = nrow(vint), latest_rows = nrow(latest),
    latest_date_min = as.character(min(latest$date)),
    latest_date_max = as.character(max(latest$date)),
    first_nonzero_US = as.character(first_nonzero),
    n_locations = length(unique(latest$target_group)),
    territory_rows = table(terr$target_group) |> as.list() |> lapply(as.integer)
  )
  msg("  as_of %s .. %s (%d snapshots); vintage rows %d; latest rows %d (%d groups, %s .. %s); first nonzero US %s",
      min(asofs), max(asofs), length(asofs), nrow(vint), nrow(latest),
      length(unique(latest$target_group)), min(latest$date), max(latest$date), first_nonzero)
}
summary_out$us <- us_summary

# ---------------------------------------------------------------------------
# B) WHO FluNet
# ---------------------------------------------------------------------------

msg("== B) WHO FluNet")
flunet_countries <- c("AUS", "CHL", "ARG", "PRY", "ZAF", "URY",   # southern temperate
                      "SGP", "BRA", "COL", "PER", "THA",          # tropical
                      "FRA")                                      # northern contrast
who_start <- as.Date("2010-01-01")
gap_since <- as.Date("2015-01-01")
compl_since <- as.Date("2023-01-01")

who_url <- function(view, iso, select) {
  build_url(paste0("https://xmart-api-public.who.int/FLUMART/", view), c(
    "$format" = "csv",
    "$filter" = sprintf("COUNTRY_CODE eq '%s'", iso),
    "$select" = select
  ))
}

# Fill short gaps, write app-format file, return summary for one series.
write_app_series <- function(df, group, file) {
  f <- fill_short_gaps(df$date, df$value)
  out <- data.frame(date = f$data$date, target_group = group, value = f$data$value)
  check_tidy(out, c("date", "target_group"), group)
  write_csv(out, file.path(data_dir, file))
  last <- max(df$date)
  exp_weeks <- if (last >= compl_since) length(seq(compl_since + ((7 - as.integer(format(compl_since, "%u"))) %% 7),
                                                   last, by = 7)) else 0
  obs_weeks <- sum(df$date >= compl_since)
  long <- f$gaps |> filter(gap_end >= gap_since)
  list(rows = nrow(out), date_min = as.character(min(out$date)), date_max = as.character(last),
       interpolated_weeks = f$n_interpolated,
       long_gaps_since_2015 = nrow(long),
       long_gap_weeks_since_2015 = sum(long$weeks),
       long_gaps = if (nrow(long)) paste0(long$gap_start, "..", long$gap_end, " (", long$weeks, "w)") else character(),
       observed_weeks_since_2023 = obs_weeks, expected_weeks_since_2023 = exp_weeks,
       completeness_since_2023 = if (exp_weeks > 0) round(obs_weeks / exp_weeks, 3) else NA)
}

flunet_all <- list()
flunet_summary <- list()
for (iso in flunet_countries) {
  p <- fetch(who_url("VIW_FNT", iso,
                     "COUNTRY_CODE,ISO_WEEKSTARTDATE,ISO_YEAR,ISO_WEEK,ORIGIN_SOURCE,INF_A,INF_B,INF_ALL,SPEC_PROCESSED_NB"),
             sprintf("who_flunet_%s.csv", iso))
  raw <- read_csv(p, col_types = cols(.default = col_character()), progress = FALSE) |>
    mutate(across(c(INF_A, INF_B, INF_ALL), as.numeric))
  wk <- raw |>
    mutate(row_val = coalesce(INF_ALL,
                              ifelse(is.na(INF_A) & is.na(INF_B), NA_real_,
                                     coalesce(INF_A, 0) + coalesce(INF_B, 0))),
           date = as.Date(ISO_WEEKSTARTDATE) + 6) |>
    group_by(country_code = COUNTRY_CODE, date) |>
    summarise(value = if (all(is.na(row_val))) NA_real_ else sum(row_val, na.rm = TRUE),
              .groups = "drop") |>
    filter(date >= who_start, !is.na(value)) |>
    arrange(date)
  if (!nrow(wk)) { msg("  %s: no data", iso); next }
  flunet_all[[iso]] <- wk
  s <- write_app_series(wk, iso, sprintf("who_%s.csv", iso))
  s$all_na_weeks_dropped <- raw |> mutate(date = as.Date(ISO_WEEKSTARTDATE) + 6) |>
    filter(date >= who_start) |> group_by(date) |>
    summarise(x = all(is.na(INF_A) & is.na(INF_B) & is.na(INF_ALL)), .groups = "drop") |>
    pull(x) |> sum()
  flunet_summary[[iso]] <- s
  msg("  %s: %d rows %s..%s, interp %d wk, long gaps since 2015: %d, completeness since 2023: %.3f",
      iso, s$rows, s$date_min, s$date_max, s$interpolated_weeks,
      s$long_gaps_since_2015, s$completeness_since_2023)
}
flunet_df <- bind_rows(flunet_all)
check_tidy(flunet_df, c("country_code", "date"), "who_flunet")
write_csv(flunet_df, file.path(data_dir, "who_flunet.csv"))
summary_out$who_flunet <- flunet_summary

# ---------------------------------------------------------------------------
# C) WHO FluID SARI
# ---------------------------------------------------------------------------

msg("== C) WHO FluID SARI")
sari_countries <- c("CHL", "ARG", "PRY", "ZAF", "BRA", "COL")
sari_summary <- list()
for (iso in sari_countries) {
  p <- fetch(who_url("VIW_FID_EPI", iso, "COUNTRY_CODE,ISO_WEEKSTARTDATE,AGEGROUP_CODE,SARI_CASE"),
             sprintf("who_fluid_%s.csv", iso))
  raw <- read_csv(p, col_types = cols(.default = col_character()), progress = FALSE) |>
    mutate(SARI_CASE = as.numeric(SARI_CASE),
           is_all = toupper(AGEGROUP_CODE) == "ALL",   # code appears as both "All" and "ALL"
           date = as.Date(ISO_WEEKSTARTDATE) + 6)
  wk <- raw |>
    group_by(date) |>
    summarise(
      all_val = if (any(is_all & !is.na(SARI_CASE))) sum(SARI_CASE[is_all], na.rm = TRUE) else NA_real_,
      # Fallback only: sum age bands. NB overlapping band schemes could double count;
      # as of 2026-11-30 every week of every country has an ALL row.
      band_val = if (any(!is_all & !is.na(SARI_CASE))) sum(SARI_CASE[!is_all], na.rm = TRUE) else NA_real_,
      .groups = "drop") |>
    mutate(value = coalesce(all_val, band_val)) |>
    filter(date >= who_start, !is.na(value)) |>
    arrange(date)
  n_fallback <- sum(is.na(wk$all_val))
  if (!nrow(wk)) { msg("  %s: no SARI data", iso); next }
  s <- write_app_series(wk, paste0(iso, " SARI"), sprintf("who_sari_%s.csv", iso))
  s$weeks_from_band_sum <- n_fallback
  sari_summary[[iso]] <- s
  msg("  %s SARI: %d rows %s..%s, band-sum weeks %d, interp %d wk, long gaps since 2015: %d, completeness since 2023: %.3f",
      iso, s$rows, s$date_min, s$date_max, n_fallback, s$interpolated_weeks,
      s$long_gaps_since_2015, s$completeness_since_2023)
}
summary_out$who_sari <- sari_summary

write_json(summary_out, file.path(data_dir, "fetch_summary.json"), auto_unbox = TRUE, pretty = TRUE)
msg("== done; summary in %s", file.path(data_dir, "fetch_summary.json"))
