# Plain-language comparison summary, zone descriptions and comparison tables.

summary_scores <- function(ensemble = 0.9, best = 0.85, cov = 0.86, n = c(100, 100, 100, 100)) {
  tibble::tibble(
    model = c("Regular Baseline", "Ensemble", "INFLAenza", "Copycat"),
    mean_relative_wis = c(1, ensemble, best, 1.05),
    coverage_95 = c(0.9, cov, 0.9, 0.8),
    n_forecast_targets = n
  )
}

test_that("the comparison summary describes the ensemble, best model and coverage", {
  s <- retrospective_plain_summary(summary_scores(), n_dates = 26)
  expect_length(s, 3)
  expect_equal(s[[1]], "Over 26 past forecast dates, the combined forecast was 10% more accurate than the Regular Baseline.")
  expect_equal(s[[2]], "INFLAenza was the most accurate single model (15% more accurate than the Regular Baseline), ahead of the combined forecast.")
  expect_match(s[[3]], "contained the true value 86% of the time, close to the 95%")
})

test_that("the comparison summary flags narrow ranges, ties, worse models and uneven counts", {
  s <- retrospective_plain_summary(summary_scores(ensemble = 1.01, best = 1.2, cov = 0.7, n = c(100, 100, 90, 100)))
  expect_match(s[[1]], "^The combined forecast was about as accurate as the Regular Baseline\\.$")
  expect_match(s[[2]], "Copycat was the most accurate single model \\(5% less accurate")
  expect_match(s[[3]], "so they were too narrow")
  expect_match(s[[4]], "scored on fewer forecasts")
})

test_that("the comparison summary works without an ensemble and is empty without relative scores", {
  no_ens <- summary_scores() |> dplyr::filter(model != "Ensemble")
  s <- retrospective_plain_summary(no_ens, n_dates = 1)
  expect_match(s[[1]], "^Over 1 past forecast date, INFLAenza was the most accurate model, 15% more accurate")
  expect_match(s[[2]], "^INFLAenza's 95% ranges")

  no_ref <- summary_scores() |> dplyr::mutate(mean_relative_wis = NA_real_)
  expect_length(retrospective_plain_summary(no_ref), 0)
})

test_that("the comparison summary says when a simple baseline beat every model", {
  scores <- summary_scores(ensemble = 1.08, best = 1.1) |>
    dplyr::bind_rows(tibble::tibble(model = "Optimal Baseline", mean_relative_wis = 0.93,
                                    coverage_95 = 0.9, n_forecast_targets = 100))
  s <- retrospective_plain_summary(scores)
  expect_true(any(grepl("^The simple Optimal Baseline did better than every model \\(7% more accurate", s)))
  expect_false(any(grepl("did better than every model", retrospective_plain_summary(summary_scores()))))
})

test_that("zones are described by when their season runs", {
  expect_match(zone_season_description("E"), "May.November")
  expect_match(zone_season_description("a"), "October.April")
  expect_null(zone_season_description("Z"))
  expect_match(as.character(zone_badge("E")), "Zone E")
  expect_match(as.character(zone_badge("E")), "Southern winter season")
  expect_null(zone_badge(NA))
})

test_that("the standard comparison table has plain columns and no filter boxes", {
  scores <- tibble::tibble(
    model = c("Regular Baseline", "INFLAenza"), mean_wis = c(10, 8), mean_relative_wis = c(1, 0.8),
    mean_log_wis = c(1, 0.9), mean_relative_log_wis = c(1, 0.9), coverage_50 = c(0.5, 0.45),
    coverage_95 = c(0.9, 0.93), n_forecast_targets = c(20, 20)
  )
  standard <- retrospective_score_summary_table(scores, detailed = FALSE)
  expect_equal(standard$x$filter, "none")
  expect_true(all(c("95% coverage (target 95%)", "Forecasts scored") %in% names(standard$x$data)))
  expect_equal(standard$x$data[["95% coverage (target 95%)"]], c(90, 93))
  expect_equal(retrospective_score_summary_table(scores, detailed = TRUE)$x$filter, "top")
})

test_that("the target-group heatmap angles labels when there are many groups", {
  groups <- c("Overall", "Pediatric", "Adult", "Older adults", "Region 5")
  scores <- tidyr::expand_grid(model = c("Regular Baseline", "INFLAenza", "Copycat"), target_group = groups) |>
    dplyr::mutate(mean_relative_wis = 0.9, mean_wis = 1)
  p <- plot_retrospective_target_group_scores(scores)
  expect_equal(p$theme$axis.text.x$angle, 35)
  expect_equal(p$theme$plot.title.position, "plot")
  p2 <- plot_retrospective_target_group_scores(dplyr::filter(scores, target_group %in% groups[1:2]))
  expect_equal(p2$theme$axis.text.x$angle, 0)
})

# Incomplete weeks and forecast dates ------------------------------------------

weekly <- function(values, start = as.Date("2024-08-03"), group = "Overall") {
  tibble::tibble(date = start + 7 * (seq_along(values) - 1), target_group = group, value = values)
}

test_that("a latest week far below the three before it is flagged as incomplete", {
  inc <- detect_incomplete_latest_week(weekly(c(380, 400, 390, 388, 62)))
  expect_equal(nrow(inc), 1)
  expect_equal(inc$last_date, as.Date("2024-08-31"))
  expect_equal(inc$last_value, 62)
  expect_equal(nrow(detect_incomplete_latest_week(weekly(c(380, 400, 390, 388, 300)))), 0)
  expect_equal(nrow(detect_incomplete_latest_week(weekly(c(400, 62)))), 0)
})

test_that("the incomplete-week warning names its check so Results can offer a fix", {
  data_df <- weekly(c(380, 400, 390, 388, 62))
  fc <- tibble::tibble(model = "Ensemble", reference_date = max(data_df$date) + 7, horizon = 0,
                       target_group = "Overall", output_type = "quantile",
                       output_type_id = c("0.025", "0.5", "0.975"), value = c(40, 60, 90))
  w <- forecast_warnings(fc, data_df)
  expect_true("incomplete_last" %in% w$check)
  expect_match(w$message[w$check %in% "incomplete_last"], "week ending 31 Aug 2024")
})

test_that("the forecast-weeks text names the latest data used, exclusions and target weeks", {
  data_df <- weekly(c(380, 400, 390, 388, 62))   # last week ending Sat 31 Aug 2024
  d <- describe_forecast_weeks(data_df, as.Date("2024-09-04"), weeks_to_drop = 1, horizon = 4)
  expect_equal(d$text, "Latest data used: week ending 24 Aug 2024 (week ending 31 Aug 2024 excluded). Forecasting weeks ending 07 Sep – 28 Sep 2024.")
  d0 <- describe_forecast_weeks(data_df, as.Date("2024-09-04"), weeks_to_drop = 0, horizon = 1)
  expect_equal(d0$text, "Latest data used: week ending 31 Aug 2024. Forecasting weeks ending 07 Sep 2024.")
  d2 <- describe_forecast_weeks(data_df, as.Date("2024-12-25"), weeks_to_drop = 2, horizon = 3)
  expect_match(d2$text, "2 weeks ending 24 Aug 2024 – 31 Aug 2024 excluded")
  expect_match(d2$text, "28 Dec 2024 – 11 Jan 2025")
  expect_false(describe_forecast_weeks(data_df, as.Date("2024-01-01"))$ok)
})

test_that("a comparison leaves out the latest incomplete weeks of its data", {
  data_df <- dplyr::bind_rows(weekly(1:6), weekly(11:16, group = "Pediatric"))
  trimmed <- retrospective_drop_incomplete_tail(data_df, 2)
  expect_equal(max(trimmed$date), as.Date("2024-08-24"))
  expect_equal(nrow(trimmed), 8)
  expect_identical(retrospective_drop_incomplete_tail(data_df, 0), data_df)
  expect_equal(nrow(retrospective_drop_incomplete_tail(data_df, 10)), 0)
})
