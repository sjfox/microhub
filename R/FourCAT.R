# FourCAT.R
# Integration of the FourCAT transformer-based forecasting model into the
# MicroHub Shiny tool.
#
# Follows the same wrangle -> fit_process -> format_forecasts pattern as
# the other models (INFLAenza, Copycat, newGBQR). The app.R server block for
# FourCAT should mirror the INLA/Copycat blocks exactly:
#
#   fourcat_results <- fit_process_fourcat(
#     clean_data        = fcast_data(),       # already truncated by data_to_drop
#     fcast_horizon     = fcast_horizon(),    # horizon + weeks_to_drop
#     quantiles_needed  = rv$quantiles_needed,
#     seeds             = c(41L, 42L, 43L)
#   )
#   fourcat_results_formatted <- format_forecasts(
#     forecast_df = fourcat_results,
#     model_name  = "FourCAT",
#     data_df     = fcast_data(),
#     data_to_drop = input$data_to_drop
#   )
#
# Checkpoint files are expected at:
#   data/fourcat_checkpoints/checkpoint_41.pt
#   data/fourcat_checkpoints/checkpoint_42.pt
#   data/fourcat_checkpoints/checkpoint_43.pt

# Python environment setup =====================================================
#
# FourCAT runs in a separate Python subprocess instead of via reticulate.
# This avoids a native OpenMP conflict between torch and lightgbm inside the
# same R session.

# Name of the virtualenv created by setup_fourcat_env.R
FOURCAT_VENV <- "fourcat_env"

# Hardcoded checkpoint directory (relative to app working directory)
FOURCAT_CKPT_DIR <- "data/fourcat_checkpoints"

find_fourcat_python <- function(venv_name = FOURCAT_VENV) {
  workon_home <- Sys.getenv("WORKON_HOME", unset = path.expand("~/.virtualenvs"))
  reticulate_python <- Sys.getenv("RETICULATE_PYTHON", unset = NA_character_)

  candidates <- c(
    reticulate_python,
    file.path(workon_home, venv_name, "bin", "python"),
    file.path(workon_home, venv_name, "Scripts", "python.exe"),
    file.path("/opt/virtualenvs", venv_name, "bin", "python"),
    file.path("/opt/virtualenvs", venv_name, "Scripts", "python.exe"),
    file.path(path.expand("~/.virtualenvs"), venv_name, "bin", "python"),
    file.path(path.expand("~/.virtualenvs"), venv_name, "Scripts", "python.exe")
  )

  candidates <- candidates[!is.na(candidates) & nzchar(candidates)]
  existing <- candidates[file.exists(candidates)]

  if (length(existing) == 0) {
    stop(
      "FourCAT Python environment not found.\n",
      "Checked: ", paste(candidates, collapse = ", "), ".\n",
      "In Docker, rebuild the image so /opt/virtualenvs/fourcat_env is created. ",
      "For local runs, run setup_fourcat_env.R once, then restart R and relaunch the app."
    )
  }

  existing[[1]]
}

fourcat_extract_target_group <- function(grouping_var) {
  grouping_var <- as.character(grouping_var)
  parsed <- stringr::str_split_fixed(grouping_var, "\\|\\|", 2)
  dplyr::if_else(nzchar(parsed[, 2]), parsed[, 2], parsed[, 1])
}

run_fourcat_cli <- function(
    data_folder,
    checkpoint,
    out_dir,
    input_len,
    min_series_length,
    seed
) {
  python_bin <- find_fourcat_python()
  script_path <- file.path(FOURCAT_CKPT_DIR, "infer_pinball_realtime.py")

  if (!file.exists(script_path)) {
    stop("FourCAT inference script not found: ", normalizePath(script_path, mustWork = FALSE))
  }

  args <- c(
    script_path,
    "--data_folder", data_folder,
    "--checkpoint", checkpoint,
    "--out_dir", out_dir,
    "--input_len", as.character(input_len),
    "--horizons", as.character(0:10),
    "--min_series_length", as.character(min_series_length),
    "--latest_only",
    "--zone_col", "zone",
    "--seed", as.character(seed)
  )

  stdout_path <- tempfile("fourcat_stdout_", fileext = ".log")
  stderr_path <- tempfile("fourcat_stderr_", fileext = ".log")
  on.exit(unlink(c(stdout_path, stderr_path)), add = TRUE)

  status <- system2(
    python_bin,
    args = args,
    stdout = stdout_path,
    stderr = stderr_path
  )

  read_log_tail <- function(path, n = 80L) {
    if (!file.exists(path) || file.size(path) == 0) {
      return(character())
    }
    utils::tail(readLines(path, warn = FALSE), n = n)
  }

  output <- c(read_log_tail(stdout_path), read_log_tail(stderr_path))

  if (!identical(status, 0L)) {
    stop(
      "FourCAT inference failed for seed ", seed, ".\n",
      paste(output, collapse = "\n")
    )
  }

  forecast_path <- file.path(out_dir, "forecasts.csv")
  if (!file.exists(forecast_path)) {
    stop("FourCAT did not produce forecasts.csv at ", forecast_path)
  }

  readr::read_csv(forecast_path, show_col_types = FALSE)
}

# Wrangle data for FourCAT =====================================================

#' Prepare Shiny upload data for FourCAT inference.
#'
#' The FourCAT Python data loader (SurveillanceDataLoader) expects:
#'   - Each filename in the format: source_disease_groupingvar.csv
#'   - Specific columns: source, disease, year, epiweek, week, date,
#'     grouping_var_type, population, value, rate, raw_rate, grouping_var_1
#'
#' The Shiny upload only provides date, target_group, value. This function
#' adds the required stub columns and writes one CSV per target_group to a
#' temporary directory, using a fixed filename format that satisfies the
#' loader. The temp directory is cleaned up after inference.
#'
#' @param clean_data  Data frame from fcast_data() — already truncated to the
#'                    correct number of dropped weeks and filtered to
#'                    date <= forecast_date. Columns: date, target_group, value.
#' @return Path to the temporary data folder (character).

wrangle_fourcat <- function(clean_data, zone) {

  # Create a fresh temp directory for this run
  tmp_dir <- file.path(tempdir(), paste0("fourcat_", format(Sys.time(), "%Y%m%d%H%M%S")))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

  # One CSV per target_group — each becomes one series in the loader
  groups <- unique(clean_data$target_group)

  for (grp in groups) {

    grp_data <- clean_data |>
      dplyr::filter(target_group == grp) |>
      dplyr::arrange(date) |>
      dplyr::mutate(
        source            = "MicroHub",
        disease           = "respiratory",
        year              = lubridate::year(date),
        week              = lubridate::isoweek(date),
        epiweek           = MMWRweek::MMWRweek(date)$MMWRweek,
        grouping_var_type = "target_group",
        grouping_var_1    = target_group,
        population        = NA_real_,
        rate              = NA_real_,
        raw_rate          = NA_real_,
        zone              = zone
      ) |>
      dplyr::select(
        source, disease, year, epiweek, week, date,
        grouping_var_type, grouping_var_1,
        population, value, rate, raw_rate,
        zone
      )

    # Sanitise group name for use in filename:
    # replace spaces and special characters with underscores
    grp_safe <- gsub("[^A-Za-z0-9]", "_", grp)

    # Filename must satisfy loader format: source_disease_groupingvar.csv
    fname <- paste0("MicroHub_respiratory_", grp_safe, ".csv")

    readr::write_csv(grp_data, file.path(tmp_dir, fname))
  }

  return(tmp_dir)
}

# Fit and process FourCAT ======================================================

#' Run FourCAT inference across multiple seeds and return quantile forecasts.
#'
#' Horizon numbering: FourCAT internally uses horizons 0..fcast_horizon-1
#' relative to the last date in clean_data. format_forecasts() in data_utils.R
#' then handles the reference_date assignment and horizon re-labeling to match
#' the other models, so no special treatment is needed here.
#'
#' @param clean_data       Data frame from fcast_data(). Columns: date,
#'                         target_group, value.
#' @param fcast_horizon    Kept for API consistency with other models but not
#'                         used internally — the checkpoint horizon count is fixed
#'                         at training time and is inferred from the checkpoint.
#' @param quantiles_needed Numeric vector of quantile levels (e.g. rv$quantiles_needed).
#' @param seeds            Integer vector of seeds. A checkpoint file named
#'                         checkpoint_{seed}.pt must exist in FOURCAT_CKPT_DIR
#'                         for each seed.
#' @param input_len        Input window length passed to the Python model (default 32).
#' @param min_series_length Minimum series length for the Python dataset builder (default 40).
#' @return Data frame with columns: horizon, target_group, output_type,
#'         output_type_id, value. Ready for format_forecasts().

fit_process_fourcat <- function(
    clean_data,
    fcast_horizon,
    quantiles_needed,
    zone,
    seeds             = c(41L, 42L, 43L),
    input_len         = 32L,
    min_series_length = 40L,
    data_type         = "count"
) {
  # data_type is accepted only for signature parity with every other
  # fit_process_*() model -- it has NO effect on FourCAT's own inference.
  # The checkpoint was trained purely on count data and is not adapted for
  # proportions (see modal-data-type.md); this parameter is deliberately a
  # no-op here rather than silently reinterpreting the model's output.

  # --- 1. Write temp CSVs in FourCAT loader format ---
  tmp_data_dir <- wrangle_fourcat(clean_data, zone = zone)
  on.exit(unlink(tmp_data_dir, recursive = TRUE), add = TRUE)

  # Always pass the fixed horizon sequence the checkpoint was trained on (0:4).
  # fcast_horizon is intentionally NOT used here — the checkpoint has a fixed
  # output head of 5 horizons and will error if given a different count.
  # format_forecasts() in data_utils.R handles horizon re-labeling and dropping
  # of backfill weeks afterward, exactly as it does for every other model.
  # --- 2. Run inference for each seed ---
  seed_results <- purrr::map(seeds, function(s) {

    ckpt_path <- file.path(FOURCAT_CKPT_DIR, paste0("checkpoint_", s, ".pt"))

    if (!file.exists(ckpt_path)) {
      stop(sprintf(
        "FourCAT checkpoint not found for seed %d.\nExpected: %s",
        s, normalizePath(ckpt_path, mustWork = FALSE)
      ))
    }

    tmp_out_dir <- file.path(tempdir(), paste0("fourcat_out_seed", s, "_",
                                               format(Sys.time(), "%Y%m%d%H%M%S")))
    on.exit(unlink(tmp_out_dir, recursive = TRUE), add = TRUE)

    run_fourcat_cli(
      data_folder       = as.character(tmp_data_dir),
      checkpoint        = as.character(ckpt_path),
      out_dir           = as.character(tmp_out_dir),
      input_len         = as.integer(input_len),
      min_series_length = as.integer(min_series_length),
      seed              = as.integer(s)
    ) |>
      tibble::as_tibble() |>
      dplyr::mutate(seed = s)
  })

  all_seeds <- dplyr::bind_rows(seed_results)

  # --- 3. Keep only the most recent reference_date per seed ---
  # latest_only=TRUE in the Python call should handle this, but the Python
  # groupby selects the max reference_date per (disease, grouping_var) which
  # can still return multiple dates across groups. Filtering here guarantees
  # exactly one reference_date across all groups and seeds, preventing
  # duplicate (grouping_var, horizon, quantile) rows that break spread() in
  # plot_forecasts().
  # Keep the latest window per series (not one global date) so a group whose
  # data end earlier still gets a forecast; horizons are re-derived below.
  all_seeds <- all_seeds |>
    dplyr::group_by(grouping_var) |>
    dplyr::filter(as.Date(reference_date) == max(as.Date(reference_date), na.rm = TRUE)) |>
    dplyr::ungroup()


  # --- 4. Ensemble: mean across seeds at each (grouping_var, horizon, quantile) ---
  ensembled <- all_seeds |>
    dplyr::mutate(target_end_date = as.Date(target_end_date)) |>
    dplyr::group_by(grouping_var, horizon, target_end_date, quantile) |>
    dplyr::summarise(value = mean(value, na.rm = TRUE), .groups = "drop")

  # Horizon is derived from the target date relative to each group's last
  # observation (1 = the first week after the data end), so the label can never
  # drift from the date the model actually predicted.
  last_obs <- clean_data |>
    dplyr::group_by(target_group) |>
    dplyr::summarise(last_obs_date = max(as.Date(date)), .groups = "drop")

  # --- 5. Reformat to match the output contract of all other models ---
  # Required columns: horizon, target_group, output_type, output_type_id, value
  #
  # Newer FourCAT loaders may return either a raw target group or a delimited
  # grouping key, depending on which grouping columns were present.

  result <- ensembled |>
    dplyr::mutate(
      target_group   = fourcat_extract_target_group(grouping_var),
      output_type    = "quantile",
      output_type_id = as.character(round(as.numeric(quantile), 3)),
      value          = pmax(value, 0),          # clip negatives before rounding
      value          = round(value, 0)
    ) |>
    dplyr::left_join(last_obs, by = "target_group") |>
    dplyr::mutate(
      horizon = as.integer(round(as.numeric(target_end_date - last_obs_date) / 7))
    ) |>
    dplyr::filter(horizon >= 1L) |>
    dplyr::filter(horizon <= fcast_horizon) |>
    dplyr::select(horizon, target_group, output_type, output_type_id, value) |>
    dplyr::arrange(target_group, horizon, output_type_id)

  return(result)
}
