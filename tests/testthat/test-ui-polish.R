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
