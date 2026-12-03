# Forecast safeguards ==========================================================
# Two checks ported from the lab's operational pipeline (foxforecastingops
# R/forecast-validation.R apply_growth_cap() and R/forecast-checks.R
# check_forecasts()), adapted to MicroHub's single-target, target_group data.

# Growth cap ------------------------------------------------------------------
# No quantile may exceed ratio[k] x max(last observed value, floor), where k is
# the number of weeks between the last observation and the forecast week and
# ratio[k] is the 99th percentile of k-week increases seen in the user's own
# history (pooled across target groups). A forecast therefore never puts more
# than about 1% of its mass above a rise the data have rarely shown. In the
# lab's backtests this improved Copycat-style forecasts (relative WIS
# 0.90-0.99) and removed absurd upper tails; it was neutral for INFLAenza.

growth_cap_floor <- function(values, data_type = "count") {
  positive <- values[is.finite(values) & values > 0]
  if (length(positive) == 0) return(if (identical(data_type, "count")) 1 else 1e-6)
  floor_value <- stats::quantile(positive, 0.1, names = FALSE)
  if (identical(data_type, "count")) max(5, floor_value) else floor_value
}

#' 99th-percentile k-week growth ratios from a training data frame
#' (date, target_group, value). Returns a numeric vector indexed by k, or NULL
#' when there is too little history to estimate it.
growth_cap_ratios <- function(train_df, max_k, data_type = "count",
                              prob = 0.99, min_pairs = 30L) {
  if (is.null(train_df) || nrow(train_df) == 0 || max_k < 1) return(NULL)
  floor_value <- growth_cap_floor(train_df$value, data_type)
  df <- train_df |>
    dplyr::mutate(date = as.Date(date)) |>
    dplyr::arrange(target_group, date)
  ratios <- vapply(seq_len(max_k), function(k) {
    pairs <- df |>
      dplyr::group_by(target_group) |>
      dplyr::mutate(future = dplyr::lead(value, k),
                    future_date = dplyr::lead(date, k)) |>
      dplyr::ungroup() |>
      dplyr::filter(is.finite(future), as.numeric(future_date - date) == 7 * k,
                    value >= floor_value)
    if (nrow(pairs) < min_pairs) return(NA_real_)
    stats::quantile(pairs$future / pairs$value, prob, names = FALSE)
  }, numeric(1))
  if (all(is.na(ratios))) return(NULL)
  # Fill gaps from the nearest shorter horizon; never cap below "no growth".
  for (k in seq_along(ratios)) {
    if (is.na(ratios[k])) ratios[k] <- if (k > 1) ratios[k - 1] else 1
  }
  pmax(cummax(ratios), 1)
}

#' Cap a raw model forecast (horizon = weeks after the last observation,
#' target_group, output_type_id, value) using the training data it was fit on.
#' Returns the capped forecast with attribute "capped_rows" (number of values
#' lowered).
apply_growth_cap <- function(forecast_df, train_df, data_type = "count") {
  if (is.null(forecast_df) || nrow(forecast_df) == 0) return(forecast_df)
  max_k <- max(1L, as.integer(max(forecast_df$horizon, na.rm = TRUE)))
  ratios <- growth_cap_ratios(train_df, max_k, data_type)
  if (is.null(ratios)) return(forecast_df)
  floor_value <- growth_cap_floor(train_df$value, data_type)
  last_values <- train_df |>
    dplyr::mutate(date = as.Date(date)) |>
    dplyr::group_by(target_group) |>
    dplyr::filter(date == max(date)) |>
    dplyr::summarise(last_value = max(value), .groups = "drop") |>
    dplyr::mutate(target_group = as.character(target_group))
  capped <- forecast_df |>
    dplyr::mutate(.tg = as.character(target_group)) |>
    dplyr::left_join(last_values, by = c(.tg = "target_group")) |>
    dplyr::mutate(
      .k = pmin(pmax(as.integer(horizon), 1L), length(ratios)),
      .limit = ratios[.k] * pmax(last_value, floor_value),
      .limit = dplyr::if_else(is.na(.limit), Inf, .limit),
      .limit = if (identical(data_type, "proportion")) pmin(.limit, 1) else .limit,
      .was_capped = value > .limit,
      value = pmin(value, .limit)
    )
  n_capped <- sum(capped$.was_capped, na.rm = TRUE)
  out <- dplyr::select(capped, dplyr::all_of(names(forecast_df)))
  attr(out, "capped_rows") <- n_capped
  out
}

# Incomplete latest week --------------------------------------------------------
# A week still being reported looks like a sudden fall: the latest value is
# less than half the average of the three weeks before it. Shown on the Data
# tab next to "Exclude recent incomplete weeks", before a forecast is run.
# Returns one row per affected target group.
detect_incomplete_latest_week <- function(data_df, data_type = "count") {
  empty <- tibble::tibble(target_group = character(), last_date = as.Date(character()),
                          last_value = numeric(), prior_mean = numeric())
  if (is.null(data_df) || nrow(data_df) == 0) return(empty)
  floor_value <- growth_cap_floor(data_df$value, data_type)
  data_df |>
    dplyr::mutate(date = as.Date(date), target_group = as.character(target_group)) |>
    dplyr::filter(!is.na(value)) |>
    dplyr::arrange(target_group, date) |>
    dplyr::group_by(target_group) |>
    dplyr::summarise(last_date = max(date),
                     last_value = dplyr::last(value),
                     prior_mean = if (dplyr::n() >= 4) mean(utils::tail(value, 4)[1:3]) else NA_real_,
                     .groups = "drop") |>
    dplyr::filter(is.finite(prior_mean), prior_mean >= floor_value,
                  last_value < 0.5 * prior_mean)
}

