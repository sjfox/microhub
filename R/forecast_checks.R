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

# Recent incomplete weeks: a best guess -------------------------------------------
# The latest weeks of surveillance data are often still being reported, so
# they look too low. Late reporting has a typical shape: the latest week is
# far below where the recent trend points, the week before it less so, and
# earlier weeks are complete. A real fall usually continues a trend already
# under way, so it does not show that shape.
#
# For each target group and each candidate number of weeks k = 1..max_weeks,
# a robust log-scale trend (Theil-Sen slope) is fitted to the `trend_weeks`
# weeks before the last k and projected over them. Each of those weeks is
# expected to be at the lower of its projection and the last complete week's
# value: in a rise, a week must actually drop to look incomplete (a 4-week
# trend projected past a peak would otherwise flag the peak); in a fall, it
# must drop well below where the decline was heading. The last k weeks look
# incomplete when every one is below `threshold` x its expected value and the
# shortfall grows towards the latest week. A group's estimate is the largest
# such k (0 if none). Groups whose trend weeks average under `min_level`
# (counts) are skipped: with small numbers a week of 2 against a projection
# of 4 means nothing.
#
# Defaults were tuned on final US hospital and WHO FluNet data cut at every
# other week since 2023 (Dec 2026): with threshold 0.6 and min_level 20 a
# single complete series is flagged about 6% of the time, and a latest week
# reported at 40% of its final value is caught about 89% of the time
# (threshold 0.7: 15% and 93%; 0.5: 3% and 73%).
#
# Groups usually share one reporting system, so the recommendation is the
# estimate with the most support across groups, each group weighted by its
# level (the square root of its trend-weeks mean, so one large group cannot
# outvote all the others). Ties go to the smaller number of weeks.
#
# Returns list(weeks, groups (one row per group), n_groups, n_agree, text).
# `weeks` is NA when no estimate can be made (proportions, too little data).
estimate_incomplete_weeks <- function(data_df, data_type = "count", max_weeks = 4L,
                                      trend_weeks = 4L, threshold = 0.6, min_level = 20) {
  none <- function(text) list(weeks = NA_integer_, groups = tibble::tibble(), n_groups = 0L,
                              n_agree = 0L, text = text)
  if (identical(data_type, "proportion")) {
    return(none("This estimate works for counts only: late reports lower both parts of a proportion, so incomplete weeks don't show up as a drop."))
  }
  if (is.null(data_df) || nrow(data_df) == 0) return(none("Upload data to see an estimate."))

  theil_sen <- function(y) {
    x <- seq_along(y)
    pairs <- utils::combn(length(y), 2)
    slope <- stats::median((y[pairs[2, ]] - y[pairs[1, ]]) / (x[pairs[2, ]] - x[pairs[1, ]]))
    c(intercept = stats::median(y - slope * x), slope = slope)
  }
  one_group <- function(dates, values) {
    n <- length(values)
    best <- 0L; ratios_best <- numeric(); level <- NA_real_
    for (k in seq_len(max_weeks)) {
      if (n < k + trend_weeks) break
      base <- values[(n - k - trend_weeks + 1):(n - k)]
      if (k == 1) level <- mean(base)
      if (mean(base) < min_level) { if (k == 1) return(NULL) else break }
      fit <- theil_sen(log(base + 1))
      projected <- exp(fit[["intercept"]] + fit[["slope"]] * (trend_weeks + seq_len(k))) - 1
      # Never expect more than the last complete week: projecting a steep rise
      # forward would make a real peak or plateau look like missing reports.
      expected <- pmax(pmin(projected, utils::tail(base, 1)), min_level)
      ratios <- values[(n - k + 1):n] / expected
      # every one of the last k weeks is short, and the shortfall grows towards
      # the latest week (small tolerance for noise)
      if (all(ratios < threshold) && all(diff(ratios) <= 0.05)) {
        best <- k; ratios_best <- ratios
      }
    }
    if (is.na(level)) return(NULL)
    list(weeks = best, level = level, latest_ratio = if (best > 0) utils::tail(ratios_best, 1) else NA_real_,
         last_date = max(dates))
  }

  data_df <- data_df |>
    dplyr::mutate(date = as.Date(date), target_group = as.character(target_group)) |>
    dplyr::filter(!is.na(value)) |>
    dplyr::arrange(target_group, date)
  per_group <- lapply(split(data_df, data_df$target_group), function(g) {
    r <- one_group(g$date, g$value)
    if (is.null(r)) return(NULL)
    tibble::tibble(target_group = g$target_group[[1]], weeks = r$weeks, level = r$level,
                   latest_ratio = r$latest_ratio, last_date = r$last_date)
  })
  groups <- dplyr::bind_rows(per_group)
  if (nrow(groups) == 0) {
    return(none(sprintf("Not enough data to estimate: each group needs at least %d weeks, averaging %s or more, before the latest weeks.",
                        trend_weeks + 1L, format(min_level))))
  }

  support <- tapply(sqrt(groups$level), groups$weeks, sum)
  weeks <- as.integer(names(support)[which(support == max(support))[1]])
  agree <- groups[groups$weeks == weeks, , drop = FALSE]
  n_groups <- nrow(groups); n_agree <- nrow(agree)
  # the latest week of the groups described (groups can end on different weeks)
  last_date <- format(max(agree$last_date), "%d %b %Y")
  where <- if (n_groups == 1) "" else sprintf("In %d of %d groups, ", n_agree, n_groups)
  cap <- function(x) paste0(toupper(substring(x, 1, 1)), substring(x, 2))
  detail <- if (weeks == 0) {
    sprintf("the latest weeks are in line with the %d weeks before them.", trend_weeks)
  } else {
    short <- round(100 * (1 - agree$latest_ratio))
    short_txt <- if (min(short) == max(short)) paste0(min(short), "%") else paste0(min(short), "\u2013", max(short), "%")
    if (weeks == 1) {
      sprintf("the latest week (ending %s) is %s below what the %d weeks before it suggest. A real fall in cases can look similar, so check the plot.",
              last_date, short_txt, trend_weeks)
    } else {
      sprintf("the latest %d weeks (to %s) are below what the %d weeks before them suggest, more so each week (the latest is %s below). A real fall in cases can look similar, so check the plot.",
              weeks, last_date, trend_weeks, short_txt)
    }
  }
  text <- paste0("Best guess: exclude ", weeks, if (weeks == 1) " week. " else " weeks. ",
                 if (nzchar(where)) paste0(where, detail) else cap(detail))
  list(weeks = weeks, groups = groups, n_groups = n_groups, n_agree = n_agree, text = text)
}

