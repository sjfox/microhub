flex_test_data <- function(end_date = as.Date("2025-03-01"), n_weeks = 170) {
  dates <- seq(end_date - lubridate::weeks(n_weeks - 1), end_date, by = "week")
  # Northern-hemisphere style seasonality peaking around early January.
  doy <- as.numeric(format(dates, "%j"))
  signal <- 40 + 300 * exp(-((((doy + 182) %% 365) - 182) / 30)^2)
  set.seed(1)
  dplyr::bind_rows(
    tibble::tibble(date = dates, target_group = "Adult",
                   value = round(signal * stats::runif(length(dates), 0.85, 1.15))),
    tibble::tibble(date = dates, target_group = "Pediatric",
                   value = round(0.4 * signal * stats::runif(length(dates), 0.85, 1.15)))
  )
}

flex_q_levels <- c(0.025, 0.25, 0.5, 0.75, 0.975)

flex_fast_args <- function(data, ...) {
  utils::modifyList(
    list(
      clean_data = data,
      fcast_horizon = 4,
      quantiles_needed = flex_q_levels,
      seasonality = "A",
      num_bags = 10,
      nrounds = 10
    ),
    list(...)
  )
}

expect_flex_forecast_shape <- function(out, horizons = 1:4, groups = c("Adult", "Pediatric")) {
  expect_named(out, c("horizon", "target_group", "output_type", "output_type_id", "value"))
  expect_equal(nrow(out), length(horizons) * length(groups) * length(flex_q_levels))
  expect_setequal(unique(out$horizon), horizons)
  expect_setequal(unique(out$target_group), groups)
  expect_true(all(out$output_type == "quantile"))
  expect_type(out$output_type_id, "character")
  expect_true(all(is.finite(out$value)))
  expect_true(all(out$value >= 0))

  monotone <- out |>
    dplyr::mutate(q = as.numeric(output_type_id)) |>
    dplyr::group_by(target_group, horizon) |>
    dplyr::arrange(q, .by_group = TRUE) |>
    dplyr::summarise(ok = all(diff(value) >= -1e-8), .groups = "drop")
  expect_true(all(monotone$ok))
}

test_that("northern zone seasons do not split December/January", {
  dates <- as.Date(c("2023-07-29", "2023-08-05", "2023-12-30", "2024-01-06", "2024-07-27"))
  info <- newgbqr_season_info(dates, newgbqr_season_start_week("A"))
  # 2023-07-29 is MMWR week 30 (previous season); week 31 starts the 2023 season.
  expect_equal(info$season, c(2022L, 2023L, 2023L, 2023L, 2023L))
  expect_equal(info$season_week[2], 1L)
  expect_equal(info$season_week[4] - info$season_week[3], 1L)

  wrangled <- wrangle_newgbqr_for_app(
    tibble::tibble(date = dates, target_group = "Adult", value = 1:5),
    seasonality = "A"
  )
  dec_jan <- wrangled$wk_end_date %in% as.Date(c("2023-12-30", "2024-01-06"))
  expect_equal(length(unique(wrangled$season[dec_jan])), 1L)
})

test_that("unknown seasonality keeps the legacy MMWR-year season", {
  dates <- as.Date(c("2023-12-30", "2024-01-06"))
  info <- newgbqr_season_info(dates, newgbqr_season_start_week(NULL))
  mmwr <- MMWRweek::MMWRweek(dates)
  expect_equal(info$season, as.integer(mmwr$MMWRyear))
  expect_equal(info$season_week, as.integer(mmwr$MMWRweek))
  expect_false(newgbqr_zone_has_season(NULL))
  expect_true(newgbqr_zone_has_season("E"))
})

test_that("southern zones start the season about 26 weeks after northern ones", {
  expect_equal(newgbqr_season_start_week("A") - newgbqr_season_start_week("E"), 26L)
  # Zone E peak (MMWR week 27) lands mid-season, not at a season boundary.
  peak <- newgbqr_mmwr_to_season_week(default_gbqr_peak_week("E"), newgbqr_season_start_week("E"))
  expect_true(peak > 6 && peak < 45)
})

test_that("in-season filter drops off-season training rows but keeps short groups", {
  df <- tibble::tibble(
    location = "X",
    target_group = rep(c("long", "short"), times = c(60, 10)),
    season_week = c(1:52, 1:8, 1:10),
    delta_target = 0
  )
  out <- filter_newgbqr_in_season_training(df, c(6L, 45L), min_rows = 12)
  long <- out[out$target_group == "long", ]
  expect_true(all(long$season_week >= 6 & long$season_week <= 45))
  expect_equal(sum(out$target_group == "short"), 10L)
})

test_that("flexGBQR full and fast methods return hub-shaped monotone quantiles", {
  data <- flex_test_data()
  full <- do.call(fit_process_flexgbqr, flex_fast_args(data, fit_method = "full"))
  fast <- do.call(fit_process_flexgbqr, flex_fast_args(data, fit_method = "fast"))
  expect_flex_forecast_shape(full)
  expect_flex_forecast_shape(fast)

  global <- do.call(fit_process_flexgbqr, flex_fast_args(data, fit_method = "fast", model_type = "global"))
  expect_flex_forecast_shape(global)
})

test_that("newGBQR and parGBQR wrappers equal flexGBQR with the same seed", {
  data <- flex_test_data()
  expect_equal(
    do.call(fit_process_newgbqr, flex_fast_args(data)),
    do.call(fit_process_flexgbqr, flex_fast_args(data, fit_method = "full"))
  )
  expect_equal(
    do.call(fit_process_pargbqr, flex_fast_args(data)),
    do.call(fit_process_flexgbqr, flex_fast_args(data, fit_method = "fast"))
  )
})

test_that("flexGBQR fits when training data covers a single season", {
  # Regression: sample(x, 1) on a length-1 numeric x samples from 1:x, which
  # used to produce empty bags whenever only one training season existed.
  data <- flex_test_data(end_date = as.Date("2024-06-29"), n_weeks = 45)
  wrangled <- wrangle_newgbqr_for_app(data, seasonality = "A")
  expect_equal(length(unique(wrangled$season)), 1L)
  for (method in c("full", "fast")) {
    out <- do.call(fit_process_flexgbqr, flex_fast_args(data, fit_method = method))
    expect_flex_forecast_shape(out)
  }
})

test_that("forecast rows are retained when the forecast date is off-season", {
  # Ends in late July: season week ~51 for zone A, outside the 6-45 window.
  data <- flex_test_data(end_date = as.Date("2025-07-26"))
  last_week <- newgbqr_season_info(max(data$date), newgbqr_season_start_week("A"))$season_week
  expect_true(last_week > 45)

  for (method in c("full", "fast")) {
    filtered <- do.call(fit_process_flexgbqr, flex_fast_args(data, fit_method = method, in_season_only = TRUE))
    unfiltered <- do.call(fit_process_flexgbqr, flex_fast_args(data, fit_method = method, in_season_only = FALSE))
    expect_flex_forecast_shape(filtered)
    expect_equal(nrow(filtered), nrow(unfiltered))
  }
})
