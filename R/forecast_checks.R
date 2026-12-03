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
# less than half the average of the three weeks before it. Used before a
# forecast (next to "Exclude recent incomplete weeks") and in the Results
# checks. Returns one row per affected target group.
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

# Forecast warnings -------------------------------------------------------------
# Plain-language "things to check" for the Results page. Members are flagged,
# never dropped automatically: a person decides.
#   stale_data     the last observation is 2+ weeks older than the forecast's
#                  reference date, so the forecast extrapolates further
#   wide_upper     upper 97.5% bound at the last week is > 10x the recent level
#   above_record   a forecast value is > 1.5x the highest week on record
#   models_differ  two models' central forecasts for the last week differ > 2x
#   incomplete_last the latest week is < half the average of the 3 before it

forecast_warnings <- function(forecasts, data_df, data_type = "count",
                              wide_factor = 10, record_factor = 1.5,
                              models_factor = 2, join_factor = 4) {
  # Read before any dplyr step drops the attribute (R/data_utils.R remove_seasons()).
  season_joins <- attr(data_df, "season_joins")
  empty <- tibble::tibble(level = character(), model = character(),
                          target_group = character(), message = character(), check = character())
  if (is.null(forecasts) || nrow(forecasts) == 0 || is.null(data_df) || nrow(data_df) == 0) {
    return(empty)
  }
  fmt <- function(x) if (identical(data_type, "proportion")) format(signif(x, 2)) else
    format(round(x), big.mark = ",")
  floor_value <- growth_cap_floor(data_df$value, data_type)
  data_df <- data_df |> dplyr::mutate(date = as.Date(date), target_group = as.character(target_group))
  per_group <- data_df |>
    dplyr::group_by(target_group) |>
    dplyr::summarise(last_date = max(date), record = max(value, na.rm = TRUE),
                     last_value = value[which.max(date)], .groups = "drop")
  fc <- forecasts |>
    dplyr::filter(output_type == "quantile") |>
    dplyr::mutate(level = round(as.numeric(as.character(output_type_id)), 6),
                  target_group = as.character(target_group), model = as.character(model))
  if (nrow(fc) == 0) return(empty)
  last_h <- max(fc$horizon)
  summary <- fc |>
    dplyr::group_by(model, target_group) |>
    dplyr::summarise(
      reference_date = as.Date(dplyr::first(reference_date)),
      top = max(value),
      q975 = suppressWarnings(max(value[horizon == last_h & abs(level - 0.975) < 1e-9])),
      median_last = suppressWarnings(max(value[horizon == last_h & abs(level - 0.5) < 1e-9])),
      .groups = "drop") |>
    dplyr::left_join(per_group, by = "target_group")

  out <- list()
  # `check` names the rule, so the Results page can offer a fix for it.
  add <- function(level, model, group, message, check = NA_character_) {
    out[[length(out) + 1]] <<- tibble::tibble(level = level, model = model,
                                              target_group = group, message = message, check = check)
  }

  stale <- summary |>
    dplyr::distinct(target_group, reference_date, last_date) |>
    dplyr::mutate(gap = as.numeric(reference_date - last_date) / 7) |>
    dplyr::filter(gap >= 2)
  for (i in seq_len(nrow(stale))) {
    add("warning", "All models", stale$target_group[i], sprintf(
      "The latest data are from %s, %d weeks before the forecast date, so every forecast has to bridge that gap. Check the forecast date or upload newer data.",
      format(stale$last_date[i], "%d %b %Y"), as.integer(round(stale$gap[i]))), check = "stale_data")
  }

  #   incomplete_last  the latest week is far below the weeks before it,
  #                    which is what a week still being reported looks like
  recent <- detect_incomplete_latest_week(data_df, data_type)
  for (i in seq_len(nrow(recent))) {
    add("warning", "All models", recent$target_group[i], sprintf(
      "The latest week (%s, week ending %s) is less than half of the three weeks before it (average %s). If that week is still being reported, exclude it and generate the forecast again.",
      fmt(recent$last_value[i]), format(recent$last_date[i], "%d %b %Y"), fmt(recent$prior_mean[i])),
      check = "incomplete_last")
  }

  for (i in seq_len(nrow(summary))) {
    row <- summary[i, ]
    level <- max(row$last_value, floor_value, na.rm = TRUE)
    if (is.finite(row$q975) && row$q975 > wide_factor * level) {
      add("warning", row$model, row$target_group, sprintf(
        "The upper end of the range in week %d (%s) is %.0f times the latest value (%s). This model may be overstating how fast cases could rise.",
        last_h, fmt(row$q975), row$q975 / level, fmt(row$last_value)))
    }
    if (is.finite(row$record) && row$record >= floor_value && row$top > record_factor * row$record) {
      add("note", row$model, row$target_group, sprintf(
        "Part of the forecast range (up to %s) is %.1f times the highest week on record (%s).",
        fmt(row$top), row$top / row$record, fmt(row$record)))
    }
  }

  #   season_join    leaving out seasons joined two weeks whose values differ
  #                  by more than join_factor x the usual week-to-week change
  if (!is.null(season_joins) && nrow(season_joins) > 0) {
    big <- season_joins[is.finite(season_joins$ratio) & season_joins$ratio > join_factor, , drop = FALSE]
    for (i in seq_len(nrow(big))) {
      add("note", "All models", big$target_group[i], sprintf(
        "Leaving out seasons joined data at %s with a jump from %s to %s, about %.0f times the usual week-to-week change. This can distort forecasts; check the training series plot on the Data tab.",
        format(big$join_date[i], "%d %b %Y"), fmt(big$before[i]), fmt(big$after[i]), big$ratio[i]))
    }
  }

  members <- summary |>
    dplyr::filter(!grepl("Baseline|Ensemble", model, ignore.case = TRUE), is.finite(median_last))
  for (group in unique(members$target_group)) {
    g <- members[members$target_group == group, ]
    if (nrow(g) < 2) next
    hi <- g[which.max(g$median_last), ]
    lo <- g[which.min(g$median_last), ]
    ratio <- max(hi$median_last, floor_value) / max(lo$median_last, floor_value)
    if (ratio > models_factor) {
      add("note", paste(hi$model, "vs", lo$model), group, sprintf(
        "Models disagree in week %d: %s expects %s and %s expects %s (%.1f times apart). The combined forecast reflects this uncertainty; compare the individual model plots.",
        last_h, hi$model, fmt(hi$median_last), lo$model, fmt(lo$median_last), ratio))
    }
  }

  if (length(out) == 0) return(empty)
  dplyr::bind_rows(out) |>
    dplyr::arrange(factor(level, c("warning", "note")), target_group, model)
}
