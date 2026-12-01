##################################
# newGBQR main script for app
##################################

newgbqr_empty_forecast <- function() {
  tibble::tibble(
    horizon = integer(),
    target_group = character(),
    output_type = character(),
    output_type_id = character(),
    value = numeric()
  )
}

default_gbqr_week_windows <- function(seasonality) {
  if (seasonality == "A") {
    list(c(42, 52), c(1, 16))
  } else if (seasonality == "B") {
    list(c(39, 52), c(1, 13))
  } else if (seasonality == "C") {
    list(c(36, 52), c(1, 10))
  } else if (seasonality == "D") {
    list(c(19, 45))
  } else if (seasonality == "E") {
    list(c(19, 45))
  } else {
    stop("seasonality must be one of: A, B, C, D, E")
  }
}

default_gbqr_peak_week <- function(seasonality) {
  if (seasonality == "A") {
    5
  } else if (seasonality == "B") {
    6
  } else if (seasonality == "C") {
    51
  } else if (seasonality == "D") {
    28
  } else if (seasonality == "E") {
    27
  } else {
    stop("seasonality must be one of: A, B, C, D, E")
  }
}

# Season definition ------------------------------------------------------------
#
# A "season" is the 52/53-week block starting at a zone-specific MMWR week, so
# a northern-hemisphere winter is never split at the calendar new year (the
# old MMWRyear grouping did that, which also leaked half a winter into the
# out-of-bag seasons during season-block bagging). Mirrors the FluBoost
# definition in foxforecastingops (season starts at MMWR week 31 in the north);
# southern zones are shifted by 26 weeks. Unknown/NULL seasonality falls back to
# MMWR week 1, i.e. season = MMWRyear and season_week = MMWRweek (legacy).
newgbqr_season_start_week <- function(seasonality) {
  if (is.null(seasonality) || length(seasonality) == 0 ||
      is.na(seasonality[1]) || !nzchar(seasonality[1])) {
    return(1L)
  }
  # Zones A-E use the app-wide season definition (season_start_week() in
  # R/data_utils.R); anything else keeps calendar years.
  if (toupper(as.character(seasonality[1])) %in% c("A", "B", "C", "D", "E")) {
    season_start_week(seasonality)
  } else {
    1L
  }
}

# Whether a zone has a clear enough season to restrict training to in-season
# weeks. All current zones (A-E) do; anything else (NULL, tropical/unknown
# codes) is left unfiltered.
newgbqr_zone_has_season <- function(seasonality) {
  !is.null(seasonality) && length(seasonality) > 0 && !is.na(seasonality[1]) &&
    toupper(as.character(seasonality[1])) %in% c("A", "B", "C", "D", "E")
}

# Season label (starting MMWR year) and 1-based week-of-season for each date.
newgbqr_season_info <- function(dates, season_start_week = 1L) {
  dates <- as.Date(dates)
  season_start_week <- as.integer(season_start_week)[1]
  mmwr <- MMWRweek::MMWRweek(dates)
  season <- ifelse(
    mmwr[["MMWRweek"]] >= season_start_week,
    mmwr[["MMWRyear"]],
    mmwr[["MMWRyear"]] - 1L
  )
  seasons <- sort(unique(season))
  season_start <- MMWRweek::MMWRweek2Date(seasons, rep(season_start_week, length(seasons)))
  start_date <- season_start[match(season, seasons)]
  list(
    season = as.integer(season),
    season_week = as.integer(floor(as.numeric(dates - start_date) / 7)) + 1L
  )
}

# Convert an MMWR week (e.g. a zone peak week) to the season-relative week.
newgbqr_mmwr_to_season_week <- function(mmwr_week, season_start_week = 1L) {
  ((as.numeric(mmwr_week) - as.integer(season_start_week)) %% 52) + 1
}

wrangle_newgbqr_for_app <- function(
    clean_data,
    seasonality = NULL,
    country = "Paraguay",
    rate_per = 100000,
    data_type = "count",
    season_start_week = newgbqr_season_start_week(seasonality)
) {
  is_proportion <- identical(data_type, "proportion")
  gbqr_logit_eps <- 1e-4

  data_in <- clean_data |>
    dplyr::mutate(date = as.Date(date))

  if ("population" %in% names(data_in)) {
    data_in <- data_in |>
      dplyr::mutate(population = as.numeric(population))
  } else {
    data_in$population <- NA_real_
  }

  season_info <- newgbqr_season_info(data_in$date, season_start_week)

  # The population offset divides/rescales a count by a population size --
  # that's a different concept than "already a proportion", so it's disabled
  # outright in proportion mode even if a population column was uploaded.
  has_population <- !is_proportion && !all(is.na(data_in$population))
  if (has_population && any(!is.finite(data_in$population) | data_in$population <= 0, na.rm = TRUE)) {
    stop("When provided, population values must be finite and strictly positive for newGBQR.")
  }

  df <- data_in |>
    dplyr::transmute(
      wk_end_date = date,
      location = country,
      target_group = target_group,
      inc = pmax(value, 0),
      population = population,
      uses_population = has_population,
      season = season_info$season,
      season_week = season_info$season_week,
      log_pop = if (has_population) log(pmax(population, 1)) else NA_real_
    )

  df |>
    dplyr::mutate(
      model_inc = dplyr::if_else(
        uses_population,
        inc / population * rate_per,
        inc
      ),
      # Proportions are bounded above at 1, so they're transformed with a
      # logit instead of the 4th-root (Freeman-Tukey-style) transform used
      # for open-ended counts/rates -- a logit structurally can't simulate
      # a forecast outside (0, 1), while the 4th root has no such ceiling.
      inc_4rt = if (is_proportion) {
        qlogis(pmin(pmax(model_inc, gbqr_logit_eps), 1 - gbqr_logit_eps))
      } else {
        (model_inc + 0.01 + 0.75^4)^0.25
      }
    ) |>
    dplyr::group_by(location, target_group) |>
    dplyr::mutate(
      # The quantile-based magnitude rescale below exists to put the
      # 4th-root's positive, unbounded values on a comparable footing across
      # groups; a logit is already roughly scale-free/symmetric around 0, so
      # for proportions only the per-group mean-centering step is applied.
      inc_4rt_scale_factor = if (is_proportion) 1 else stats::quantile(inc_4rt, 0.95, na.rm = TRUE),
      inc_4rt_cs_raw = if (is_proportion) inc_4rt else inc_4rt / (inc_4rt_scale_factor + 0.01),
      inc_4rt_center_factor = mean(inc_4rt_cs_raw, na.rm = TRUE),
      inc_4rt_cs = inc_4rt_cs_raw - inc_4rt_center_factor
    ) |>
    dplyr::ungroup() |>
    dplyr::select(
      wk_end_date,
      location,
      target_group,
      inc,
      population,
      uses_population,
      season,
      season_week,
      inc_4rt_scale_factor,
      inc_4rt_center_factor,
      inc_4rt_cs,
      log_pop
    )
}

compute_newgbqr_empirical_peak_week <- function(df) {
  peak_by_group <- df |>
    dplyr::filter(!is.na(season_week), !is.na(inc_4rt_cs)) |>
    dplyr::mutate(season_week = pmin(as.integer(season_week), 52L)) |>
    dplyr::group_by(location, target_group, season_week) |>
    dplyr::summarise(mean_inc_4rt_cs = mean(inc_4rt_cs, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(location, target_group) |>
    dplyr::arrange(season_week, .by_group = TRUE) |>
    dplyr::mutate(
      smoothed_inc = slider::slide_dbl(
        mean_inc_4rt_cs,
        mean,
        .before = 1,
        .after = 1,
        .complete = FALSE,
        na.rm = TRUE
      )
    ) |>
    dplyr::arrange(dplyr::desc(smoothed_inc), dplyr::desc(mean_inc_4rt_cs), .by_group = TRUE) |>
    dplyr::slice_head(n = 1) |>
    dplyr::ungroup()

  if (nrow(peak_by_group) == 0) {
    return(26)
  }

  peak_week <- stats::median(peak_by_group$season_week, na.rm = TRUE)
  as.integer(round(peak_week))
}

resolve_newgbqr_peak_week <- function(
    df,
    peak_week_method = c("empirical", "zone", "fixed"),
    peak_week = NULL,
    seasonality = NULL,
    season_start_week = 1L
) {
  peak_week_method <- match.arg(peak_week_method)

  # "fixed" and "zone" peak weeks are MMWR weeks; the features use
  # season-relative weeks, so convert. ("empirical" is computed on the
  # season-relative season_week already.)
  if (identical(peak_week_method, "fixed")) {
    peak_week <- as.numeric(peak_week)[1]
    if (is.na(peak_week)) {
      stop("peak_week must be provided when peak_week_method = 'fixed'.")
    }
    return(newgbqr_mmwr_to_season_week(peak_week, season_start_week))
  }

  if (identical(peak_week_method, "zone")) {
    if (is.null(seasonality) || is.na(seasonality)) {
      stop("seasonality must be provided when peak_week_method = 'zone'.")
    }
    return(newgbqr_mmwr_to_season_week(default_gbqr_peak_week(seasonality), season_start_week))
  }

  compute_newgbqr_empirical_peak_week(df)
}


# Restrict training rows to in-season origin weeks (FluBoost trains on season
# weeks 6-45). Applied per location/target_group; a group whose in-season rows
# would fall below `min_rows` keeps all of its rows so short histories still
# fit. Only training rows are touched -- the forecast (test) rows come from the
# unfiltered target table in split_newgbqr_train_test().
filter_newgbqr_in_season_training <- function(target_df,
                                              in_season_weeks = c(6L, 45L),
                                              min_rows = 12L) {
  in_season_weeks <- as.integer(in_season_weeks)
  if (length(in_season_weeks) != 2 || any(is.na(in_season_weeks))) {
    stop("in_season_weeks must be two integers, e.g. c(6, 45).")
  }

  target_df |>
    dplyr::mutate(
      .flex_in_season = !is.na(season_week) &
        season_week >= in_season_weeks[1] &
        season_week <= in_season_weeks[2]
    ) |>
    dplyr::group_by(location, target_group) |>
    dplyr::mutate(
      .flex_enough = sum(.flex_in_season & !is.na(delta_target)) >= min_rows
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(.flex_in_season | !.flex_enough) |>
    dplyr::select(-".flex_in_season", -".flex_enough")
}

# flexGBQR ---------------------------------------------------------------------
#
# One gradient-boosted quantile regression pipeline with two LightGBM runners:
#   fit_method = "full": one quantile-loss model per quantile per bag (newGBQR).
#   fit_method = "fast": one median model per bag; quantiles come from
#     out-of-bag residual offsets by horizon and nearby season week (parGBQR,
#     runners in R/parGBQR.R). Roughly length(q_levels) times fewer fits.
fit_process_flexgbqr <- function(
    clean_data,
    fcast_horizon = NULL,
    quantiles_needed = NULL,
    seasonality = NULL,
    forecast_horizon = NULL,
    q_levels = NULL,
    country = "Paraguay",
    fit_method = c("fast", "full"),
    peak_week_method = c("empirical", "zone", "fixed"),
    peak_week = NULL,
    num_bags = 50,
    bag_frac_samples = 0.7,
    nrounds = 100,
    model_type = "individual",
    rate_per = 100000,
    min_train_rows = 12,
    learning_rate = 0.05,
    num_leaves = 11,
    min_data_in_leaf = 8,
    feature_fraction = 0.8,
    in_season_only = TRUE,
    in_season_weeks = c(6L, 45L),
    residual_week_window = 4L,
    min_residuals = 8L,
    progress_callback = NULL,
    data_type = "count"
) {
  fit_method <- match.arg(fit_method)

  if (is.null(fcast_horizon)) {
    fcast_horizon <- forecast_horizon
  }
  if (is.null(quantiles_needed)) {
    quantiles_needed <- q_levels
  }

  if (is.null(fcast_horizon) || is.null(quantiles_needed)) {
    stop("Provide forecast horizon and quantiles via fcast_horizon/quantiles_needed (or forecast_horizon/q_levels).")
  }

  if (!all(c("date", "target_group", "value") %in% names(clean_data))) {
    stop("clean_data must include: date, target_group, value")
  }

  forecast_horizon <- as.integer(fcast_horizon)
  if (length(forecast_horizon) != 1 || is.na(forecast_horizon) || forecast_horizon < 1) {
    stop("fcast_horizon must be a single positive integer.")
  }

  q_levels <- sort(unique(as.numeric(quantiles_needed)))
  q_levels <- q_levels[!is.na(q_levels)]
  if (length(q_levels) == 0) {
    stop("quantiles_needed must contain at least one numeric quantile.")
  }

  season_start_week <- newgbqr_season_start_week(seasonality)

  gbqr_df <- wrangle_newgbqr_for_app(
    clean_data = clean_data,
    seasonality = seasonality,
    country = country,
    rate_per = rate_per,
    data_type = data_type,
    season_start_week = season_start_week
  )

  resolved_peak_week <- resolve_newgbqr_peak_week(
    df = gbqr_df,
    peak_week_method = peak_week_method,
    peak_week = peak_week,
    seasonality = seasonality,
    season_start_week = season_start_week
  )

  forecast_date <- max(as.Date(gbqr_df$wk_end_date)) + lubridate::weeks(1)

  feat_out <- preprocess_and_prepare_newgbqr_features(
    df = gbqr_df,
    forecast_date = forecast_date,
    data_to_drop = NULL,
    forecast_horizons = seq_len(forecast_horizon),
    peak_week = resolved_peak_week
  )

  filtered_targets <- filter_newgbqr_targets_for_training(
    target_df = feat_out$target_long,
    ref_date = forecast_date,
    drop_missing_targets = FALSE
  )

  if (isTRUE(in_season_only) && newgbqr_zone_has_season(seasonality)) {
    filtered_targets <- filter_newgbqr_in_season_training(
      target_df = filtered_targets,
      in_season_weeks = in_season_weeks,
      min_rows = min_train_rows
    )
  }

  split_data <- split_newgbqr_train_test(
    df_with_pred_targets = feat_out$target_long,
    feat_names = feat_out$feature_names,
    ref_date = forecast_date,
    filtered_targets = filtered_targets
  )

  if (length(split_data) == 0) {
    return(newgbqr_empty_forecast())
  }

  train_rows <- vapply(split_data, function(x) nrow(x$df_train), integer(1))
  use_global <- identical(model_type, "global") || any(train_rows < min_train_rows)
  global_train_rows <- sum(train_rows)

  if (use_global && global_train_rows < min_train_rows) {
    return(newgbqr_empty_forecast())
  }

  runner_args <- list(
    split_data_list = split_data,
    feat_names = feat_out$feature_names,
    ref_date = forecast_date,
    num_bags = num_bags,
    q_levels = q_levels,
    bag_frac_samples = bag_frac_samples,
    nrounds = nrounds,
    learning_rate = learning_rate,
    num_leaves = num_leaves,
    min_data_in_leaf = min_data_in_leaf,
    feature_fraction = feature_fraction,
    progress_callback = progress_callback
  )

  test_preds_by_group <- if (identical(fit_method, "full")) {
    lgb_fn <- if (use_global) {
      run_quantile_lgb_bagging_newgbqr_global
    } else {
      run_quantile_lgb_bagging_newgbqr_multi_group
    }
    do.call(lgb_fn, runner_args)$test_preds_by_group
  } else {
    lgb_fn <- if (use_global) run_pargbqr_global else run_pargbqr_multi_group
    do.call(lgb_fn, c(runner_args, list(
      residual_week_window = residual_week_window,
      min_residuals = min_residuals
    )))
  }

  process_and_combine_newgbqr_forecasts(
    test_preds_by_group = test_preds_by_group,
    split_data = split_data,
    q_labels = as.character(q_levels),
    rate_per = rate_per,
    data_type = data_type
  ) |>
    dplyr::mutate(
      output_type = "quantile",
      output_type_id = as.character(output_type_id)
    ) |>
    dplyr::arrange(target_group, horizon, output_type_id) |>
    dplyr::select(
      horizon,
      target_group,
      output_type,
      output_type_id,
      value
    )
}

# Backward-compatible entry points ----------------------------------------------
# Old callers and saved configs keep working; extra flexGBQR arguments
# (in_season_only, in_season_weeks, ...) pass through `...`.

fit_process_newgbqr <- function(
    clean_data,
    fcast_horizon = NULL,
    quantiles_needed = NULL,
    seasonality = NULL,
    forecast_horizon = NULL,
    q_levels = NULL,
    country = "Paraguay",
    peak_week_method = c("empirical", "zone", "fixed"),
    peak_week = NULL,
    num_bags = 50,
    bag_frac_samples = 0.7,
    nrounds = 50,
    model_type = "individual",
    rate_per = 100000,
    min_train_rows = 12,
    learning_rate = 0.05,
    num_leaves = 11,
    min_data_in_leaf = 8,
    feature_fraction = 0.8,
    progress_callback = NULL,
    data_type = "count",
    ...
) {
  fit_process_flexgbqr(
    clean_data = clean_data,
    fcast_horizon = fcast_horizon,
    quantiles_needed = quantiles_needed,
    seasonality = seasonality,
    forecast_horizon = forecast_horizon,
    q_levels = q_levels,
    country = country,
    fit_method = "full",
    peak_week_method = peak_week_method,
    peak_week = peak_week,
    num_bags = num_bags,
    bag_frac_samples = bag_frac_samples,
    nrounds = nrounds,
    model_type = model_type,
    rate_per = rate_per,
    min_train_rows = min_train_rows,
    learning_rate = learning_rate,
    num_leaves = num_leaves,
    min_data_in_leaf = min_data_in_leaf,
    feature_fraction = feature_fraction,
    progress_callback = progress_callback,
    data_type = data_type,
    ...
  )
}

fit_process_pargbqr <- function(
    clean_data,
    fcast_horizon = NULL,
    quantiles_needed = NULL,
    seasonality = NULL,
    forecast_horizon = NULL,
    q_levels = NULL,
    country = "Paraguay",
    peak_week_method = c("empirical", "zone", "fixed"),
    peak_week = NULL,
    num_bags = 50,
    bag_frac_samples = 0.7,
    nrounds = 100,
    model_type = "individual",
    rate_per = 100000,
    min_train_rows = 12,
    learning_rate = 0.05,
    num_leaves = 11,
    min_data_in_leaf = 8,
    feature_fraction = 0.8,
    residual_week_window = 4L,
    min_residuals = 8L,
    progress_callback = NULL,
    data_type = "count",
    ...
) {
  # parGBQR historically clamped bags to [10, 100]; keep that for old callers.
  num_bags <- as.integer(num_bags)[1]
  if (is.na(num_bags)) {
    num_bags <- 50L
  }
  num_bags <- min(max(num_bags, 10L), 100L)

  fit_process_flexgbqr(
    clean_data = clean_data,
    fcast_horizon = fcast_horizon,
    quantiles_needed = quantiles_needed,
    seasonality = seasonality,
    forecast_horizon = forecast_horizon,
    q_levels = q_levels,
    country = country,
    fit_method = "fast",
    peak_week_method = peak_week_method,
    peak_week = peak_week,
    num_bags = num_bags,
    bag_frac_samples = bag_frac_samples,
    nrounds = nrounds,
    model_type = model_type,
    rate_per = rate_per,
    min_train_rows = min_train_rows,
    learning_rate = learning_rate,
    num_leaves = num_leaves,
    min_data_in_leaf = min_data_in_leaf,
    feature_fraction = feature_fraction,
    residual_week_window = residual_week_window,
    min_residuals = min_residuals,
    progress_callback = progress_callback,
    data_type = data_type,
    ...
  )
}
