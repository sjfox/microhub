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
  expect_length(s, 4)
  expect_equal(s[[1]], "Over 26 past forecast weeks, the combined forecast had 10% lower WIS than the Regular Baseline.")
  expect_equal(s[[2]], "INFLAenza was the most accurate single model (15% lower WIS than the Regular Baseline), ahead of the combined forecast.")
  expect_match(s[[3]], "contained the true value 86% of the time, close to the 95%")
  expect_match(s[[4]], "^These scores come from about one season")
  expect_false(any(grepl("about one season|not ready to share", retrospective_plain_summary(summary_scores(), n_dates = 52))))
})

test_that("the comparison summary flags narrow ranges, ties, worse models and uneven counts", {
  s <- retrospective_plain_summary(summary_scores(ensemble = 1.01, best = 1.2, cov = 0.7, n = c(100, 100, 90, 100)))
  expect_match(s[[1]], "^The combined forecast was about as accurate as the Regular Baseline\\.$")
  expect_match(s[[2]], "Copycat was the most accurate single model \\(5% higher WIS")
  expect_match(s[[3]], "^No model clearly beat the Regular Baseline, so these forecasts are not ready to share")
  expect_match(s[[4]], "so they were too narrow")
  expect_match(s[[5]], "scored on fewer forecasts")
})

test_that("the comparison summary works without an ensemble and is empty without relative scores", {
  no_ens <- summary_scores() |> dplyr::filter(model != "Ensemble")
  s <- retrospective_plain_summary(no_ens, n_dates = 1)
  expect_match(s[[1]], "^Over 1 past forecast week, INFLAenza was the most accurate model, 15% lower WIS")
  expect_match(s[[2]], "^INFLAenza's 95% ranges")
  expect_match(s[[3]], "With only 1 forecast week, small differences are not reliable")
  expect_false(any(grepl("not reliable", retrospective_plain_summary(summary_scores(), n_dates = 26))))

  no_ref <- summary_scores() |> dplyr::mutate(mean_relative_wis = NA_real_)
  expect_length(retrospective_plain_summary(no_ref), 0)
})

test_that("the comparison summary says when a simple baseline beat every model", {
  scores <- summary_scores(ensemble = 1.08, best = 1.1) |>
    dplyr::bind_rows(tibble::tibble(model = "Optimal Baseline", mean_relative_wis = 0.93,
                                    coverage_95 = 0.9, n_forecast_targets = 100))
  s <- retrospective_plain_summary(scores)
  expect_true(any(grepl("^The simple Optimal Baseline did better than every model \\(7% lower WIS", s)))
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
  expect_true(all(c("50% coverage (target 50%)", "95% coverage (target 95%)", "Forecasts scored") %in% names(standard$x$data)))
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
  expect_false(d$stale)
})

test_that("the forecast-weeks text warns when the latest data are 2 or more weeks old", {
  data_df <- weekly(c(380, 400, 390, 388, 300))   # last week ending Sat 31 Aug 2024
  d <- describe_forecast_weeks(data_df, as.Date("2024-09-18"), weeks_to_drop = 0, horizon = 4)
  expect_true(d$stale)
  expect_match(d$text, "The latest data are 3 weeks before the first forecast week")
  # Excluding recent weeks on purpose is not stale data.
  expect_false(describe_forecast_weeks(data_df, as.Date("2024-09-04"), weeks_to_drop = 2)$stale)
})

test_that("a comparison leaves out the latest incomplete weeks of its data", {
  data_df <- dplyr::bind_rows(weekly(1:6), weekly(11:16, group = "Pediatric"))
  trimmed <- retrospective_drop_incomplete_tail(data_df, 2)
  expect_equal(max(trimmed$date), as.Date("2024-08-24"))
  expect_equal(nrow(trimmed), 8)
  expect_identical(retrospective_drop_incomplete_tail(data_df, 0), data_df)
  expect_equal(nrow(retrospective_drop_incomplete_tail(data_df, 10)), 0)
})

test_that("the ensemble is shown as the combined forecast, keeping its stored name", {
  expect_identical(display_model_name(c("Ensemble", "STArima")), c("Combined forecast (Ensemble)", "STArima"))
  expect_identical(model_display_choices(c("Ensemble", "STArima")),
                   c(`Combined forecast (Ensemble)` = "Ensemble", STArima = "STArima"))
  scores <- tibble::tibble(model = c("Ensemble", "STArima"), mean_wis = 1, mean_relative_wis = c(0.8, 0.9),
                           mean_log_wis = 1, mean_relative_log_wis = 1, coverage_50 = 0.5, coverage_95 = 0.9,
                           n_forecast_targets = 10)
  expect_identical(format_retrospective_score_summary(scores)$Model, c("Combined forecast (Ensemble)", "STArima"))
})

test_that("both workflows describe INFLAenza files the same way", {
  graph <- data.frame(target_group = c("A", "B"), neighbor = c("B", "C"))
  ok <- as.character(inla_file_status_ui("neighbor_graph", list(errors = list(), warnings = list()), graph, "g.csv", "Use it."))
  expect_match(ok, "Neighbor graph loaded (g.csv): 2 neighbor pair(s). Use it.", fixed = TRUE)
  groups <- data.frame(target_group = c("A", "B", "C"), season_group = c("x", "x", "y"))
  ok <- as.character(inla_file_status_ui("season_groups", list(errors = list(), warnings = list("odd")), groups, NULL))
  expect_match(ok, "Seasonal groups loaded: 3 target group(s) assigned across 2 named group(s).", fixed = TRUE)
  expect_match(ok, "odd", fixed = TRUE)
  bad <- as.character(inla_file_status_ui("season_groups", list(errors = list("Missing column")), NULL, NULL))
  expect_match(bad, "1 error(s): the seasonal groups were not added", fixed = TRUE)
  expect_null(inla_file_status_ui("neighbor_graph", NULL, NULL, NULL))
})

test_that("both workflow pages start from the same state fields", {
  shiny::isolate({
    state <- new_workflow_state(result = NULL)
    expect_true(all(names(WORKFLOW_STATE_FIELDS) %in% names(state)))
    expect_false(state$valid_data)
    expect_true("result" %in% names(state))
  })
  expect_error(new_workflow_state(raw_data = 1), "Already a shared workflow field")
})
