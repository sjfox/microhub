# Regression tests for bugs fixed before the release that follows v2.0.0.

source(test_path("../../R/baseline-seasonal.R"))
source(test_path("../../R/FourCAT.R"))

weekly_dates <- function(n, end = as.Date("2026-11-28")) {
  seq(end - 7 * (n - 1), end, by = "week")
}

# Seasonal baseline -------------------------------------------------------------

test_that("Seasonal Baseline treats the season as a full cycle (no 51-week wrap)", {
  dates <- weekly_dates(52 * 6)
  sw <- season_week_of(dates, "A")
  truth <- function(w) 200 + 150 * sin(2 * pi * (w - 1) / 52)
  df <- tibble::tibble(date = dates, target_group = "Overall", value = round(truth(sw)))

  fc <- fit_process_baseline_seasonal(df, fcast_horizon = 4,
                                      quantiles_needed = c(0.025, 0.5, 0.975),
                                      seasonality = "A")
  med <- fc |> dplyr::filter(output_type_id == "0.5") |> dplyr::arrange(horizon)
  last_w <- tail(sw, 1)
  cycle <- season_length_weeks(season_start_year(max(dates), "A"), "A")
  fut_w <- ((last_w + seq_len(4) - 1) %% cycle) + 1
  rel_err <- abs(med$value - truth(fut_w)) / truth(fut_w)
  expect_true(all(rel_err < 0.1))
})

test_that("Seasonal Baseline is reproducible and leaves the caller's random state alone", {
  df <- tibble::tibble(date = weekly_dates(160), target_group = "Overall",
                       value = rpois(160, 50))
  set.seed(99); before <- runif(1); set.seed(99)
  a <- fit_process_baseline_seasonal(df, 3, c(0.1, 0.5, 0.9), "B")
  after <- runif(1)
  b <- fit_process_baseline_seasonal(df, 3, c(0.1, 0.5, 0.9), "B")
  expect_equal(a, b)
  expect_equal(before, after)
})

test_that("Seasonal Baseline explains when no group has enough data", {
  df <- tibble::tibble(date = weekly_dates(6), target_group = "Overall", value = 1:6)
  expect_error(fit_process_baseline_seasonal(df, 2, c(0.5), "A"), "needs at least 10 weeks")
})

# Groups that end on different weeks -----------------------------------------------

test_that("align_group_end_dates trims to the latest week every recent group has", {
  d <- weekly_dates(10)
  df <- dplyr::bind_rows(
    tibble::tibble(date = d, target_group = "A", value = 1),
    tibble::tibble(date = head(d, -1), target_group = "B", value = 1)
  )
  out <- align_group_end_dates(df)
  expect_equal(max(out$date), d[9])
  expect_equal(dplyr::n_distinct(out$date[out$target_group == "A"]), 9)
})

test_that("align_group_end_dates leaves long-stopped groups alone", {
  d <- weekly_dates(30)
  df <- dplyr::bind_rows(
    tibble::tibble(date = d, target_group = "A", value = 1),
    tibble::tibble(date = head(d, 10), target_group = "Old", value = 1)
  )
  expect_equal(align_group_end_dates(df), df)
})

# Retrospective: reporting lag and data snapshots ---------------------------------------

fake_runner_recording <- function(env) {
  list(fake = list(
    label = "Fake",
    run = function(train_data, horizon, quantiles_needed, seasonality, ...) {
      env$max_dates <- c(env$max_dates, max(train_data$date))
      env$values <- c(env$values, tail(train_data$value, 1))
      tidyr::expand_grid(horizon = seq_len(horizon), output_type_id = as.character(quantiles_needed)) |>
        dplyr::mutate(target_group = "Overall", output_type = "quantile", value = 1)
    }
  ))
}

test_that("retrospective runs can drop recent weeks and use data snapshots", {
  d <- weekly_dates(60)
  data <- tibble::tibble(date = d, target_group = "Overall", value = seq_along(d))
  ref <- d[55]

  env <- new.env(); env$max_dates <- as.Date(character()); env$values <- numeric()
  run_retrospective_forecasts(
    data = data, reference_dates = ref, models = "fake", horizon = 2,
    seasonality = "A", quantiles_needed = c(0.5),
    output_dir = withr::local_tempdir(), runners = fake_runner_recording(env),
    data_to_drop = 2L
  )
  expect_equal(env$max_dates[[1]], d[52])

  env2 <- new.env(); env2$max_dates <- as.Date(character()); env2$values <- numeric()
  snapshot <- function(reference_date) {
    data |> dplyr::filter(date < reference_date) |> dplyr::mutate(value = -1)
  }
  run_retrospective_forecasts(
    data = data, reference_dates = ref, models = "fake", horizon = 2,
    seasonality = "A", quantiles_needed = c(0.5),
    output_dir = withr::local_tempdir(), runners = fake_runner_recording(env2),
    training_data_fn = snapshot
  )
  expect_equal(env2$values[[1]], -1)
})

test_that("retrospective zip is built without an external zip program or setwd", {
  dir <- withr::local_tempdir()
  writeLines("a", file.path(dir, "one.csv"))
  dir.create(file.path(dir, "sub"))
  writeLines("b", file.path(dir, "sub", "two.csv"))
  wd <- getwd()
  z <- write_retrospective_zip(dir)
  expect_equal(getwd(), wd)
  expect_setequal(zip::zip_list(z)$filename, c("one.csv", "sub/two.csv"))
})

# FourCAT horizon labels ------------------------------------------------------------

test_that("FourCAT horizons follow the target date, one week after the last observation = 1", {
  d <- weekly_dates(60)
  clean <- tibble::tibble(date = d, target_group = "Overall", value = 100)
  last <- max(d)
  fake_cli <- function(...) {
    tidyr::expand_grid(h = 0:4, quantile = c(0.025, 0.5, 0.975)) |>
      dplyr::mutate(
        grouping_var = "target_group||Overall",
        reference_date = last + 7,
        horizon = h,
        target_end_date = last + 7 * (h + 1),
        value = 100 + h
      ) |>
      dplyr::select(-h)
  }
  ckpt_dir <- withr::local_tempdir()
  file.create(file.path(ckpt_dir, "checkpoint_1.pt"))
  old_dir <- FOURCAT_CKPT_DIR
  old_cli <- run_fourcat_cli
  assign("FOURCAT_CKPT_DIR", ckpt_dir, envir = globalenv())
  assign("run_fourcat_cli", fake_cli, envir = globalenv())
  withr::defer({
    assign("FOURCAT_CKPT_DIR", old_dir, envir = globalenv())
    assign("run_fourcat_cli", old_cli, envir = globalenv())
  })

  out <- fit_process_fourcat(clean, fcast_horizon = 3, quantiles_needed = c(0.025, 0.5, 0.975),
                             zone = "A", seeds = 1L)
  med <- out |> dplyr::filter(output_type_id == "0.5") |> dplyr::arrange(horizon)
  expect_equal(med$horizon, 1:3)
  expect_equal(med$value, c(100, 101, 102))
})

# STArima with missing weeks -------------------------------------------------------

test_that("STArima fills a few missing weeks instead of failing", {
  skip_if_not_installed("fable")
  d <- weekly_dates(170)
  set.seed(3)
  df <- tibble::tibble(date = d, target_group = "X",
                       value = round(100 + 60 * sin(2 * pi * seq_along(d) / 52) + rnorm(170, 0, 5)))
  df <- df[-c(60, 61, 120), ]
  out <- suppressWarnings(fit_process_starima(df, 2, c(0.1, 0.5, 0.9), n_sim = 100L))
  expect_equal(sort(unique(out$horizon)), 1:2)
  expect_true(all(is.finite(out$value)))
})

# Invalid forecast values -------------------------------------------------------------

test_that("groups with missing or infinite forecasts are dropped and reported, not fatal", {
  fc <- tibble::tibble(horizon = 1, target_group = c("A", "A", "B", "B"), output_type = "quantile",
                       output_type_id = rep(c("0.5", "0.9"), 2), value = c(1, 2, NA, Inf))
  out <- drop_invalid_forecast_groups(fc)
  expect_equal(out$dropped, "B")
  expect_equal(unique(out$data$target_group), "A")

  d <- weekly_dates(60)
  data <- dplyr::bind_rows(tibble::tibble(date = d, target_group = "A", value = 10),
                           tibble::tibble(date = d, target_group = "B", value = 10))
  runners <- list(fake = list(label = "Fake", run = function(train_data, horizon, quantiles_needed, seasonality, ...) {
    tidyr::expand_grid(horizon = seq_len(horizon), target_group = c("A", "B"),
                       output_type_id = as.character(quantiles_needed)) |>
      dplyr::mutate(output_type = "quantile", value = ifelse(target_group == "B", Inf, 10))
  }))
  res <- run_retrospective_forecasts(data = data, reference_dates = d[50], models = "fake", horizon = 2,
                                     seasonality = "A", quantiles_needed = c(0.25, 0.5, 0.75),
                                     output_dir = withr::local_tempdir(), runners = runners)
  expect_true(all(res$forecasts$target_group == "A"))
  expect_true(any(grepl("No valid forecast", res$failures$message)))
})

test_that("Seasonal Baseline is a typical-year forecast by default and can follow the current level", {
  dates <- weekly_dates(52 * 6)
  sw <- season_week_of(dates, "A")
  shape <- 200 + 150 * sin(2 * pi * (sw - 1) / 52)
  scale <- ifelse(seq_along(dates) > 52 * 5, 0.1, 1)  # last season reports 10x fewer
  df <- tibble::tibble(date = dates, target_group = "Overall", value = round(shape * scale))
  last_level <- mean(tail(df$value, 3))

  typical <- fit_process_baseline_seasonal(df, 2, c(0.5), "A")
  expect_true(all(typical$value > 3 * last_level))

  anchored <- fit_process_baseline_seasonal(df, 2, c(0.5), "A", anchor = TRUE)
  expect_true(all(anchored$value < 3 * last_level))
})

test_that("Compare past performance passes the Seasonal Baseline's level setting through", {
  expect_false(retrospective_default_settings()$baseline_seasonal$follow_current_level)
  runner <- retrospective_model_runners(retrospective_default_settings())$baseline_seasonal$run
  dates <- weekly_dates(52 * 6)
  sw <- season_week_of(dates, "A")
  scale <- ifelse(seq_along(dates) > 52 * 5, 0.1, 1)
  df <- tibble::tibble(date = dates, target_group = "Overall",
                       value = round((200 + 150 * sin(2 * pi * (sw - 1) / 52)) * scale))
  off <- runner(df, 2, c(0.5), "A")
  on <- runner(df, 2, c(0.5), "A", params = list(follow_current_level = TRUE))
  expect_true(all(on$value < off$value / 3))
  expect_error(retrospective_validate_model_params("baseline_seasonal",
    list(recalibrate_uncertainty = TRUE)), "only works together")
})

test_that("Seasonal Baseline keeps the typical-year uncertainty unless recalibration is asked for", {
  dates <- weekly_dates(52 * 6)
  sw <- season_week_of(dates, "A")
  withr::local_seed(3)
  df <- tibble::tibble(date = dates, target_group = "Overall",
                       value = round((200 + 150 * sin(2 * pi * (sw - 1) / 52)) *
                                       exp(cumsum(rnorm(length(dates), 0, 0.05)))))
  width <- function(fc) {
    w <- tidyr::pivot_wider(fc, names_from = output_type_id, values_from = value)
    log(w[["0.975"]] + 1) - log(w[["0.025"]] + 1)
  }
  q <- c(0.025, 0.5, 0.975)
  typical <- width(fit_process_baseline_seasonal(df, 4, q, "A"))
  level <- width(fit_process_baseline_seasonal(df, 4, q, "A", anchor = TRUE))
  recal <- width(fit_process_baseline_seasonal(df, 4, q, "A", anchor = TRUE, recalibrate = TRUE))
  expect_equal(level, typical, tolerance = 0.05)       # same log-scale width at every horizon
  expect_true(all(diff(recal) > 0))                    # recalibrated ranges widen with horizon
  expect_true(recal[1] < typical[1])
})

test_that("STArima keeps Box-Cox lambda at or above the floor", {
  skip_if_not_installed("fable")
  ts <- tsibble::as_tsibble(tibble::tibble(date = weekly_dates(60), target_group = "X",
                                           value = c(rep(0, 40), 2^(1:20))),
                            index = date, key = target_group)
  expect_gte(starima_compute_lambdas(ts)[["X"]], 0.25)
})

test_that("STArima falls back to a square-root lambda for a group it cannot estimate", {
  skip_if_not_installed("fable")
  ts <- tsibble::as_tsibble(tibble::tibble(
    date = rep(weekly_dates(60), 2),
    target_group = rep(c("OK", "BAD"), each = 60),
    value = c(10 + sin(1:60) * 5, rep(NA_real_, 60))
  ), index = date, key = target_group)
  lambdas <- starima_compute_lambdas(ts)
  expect_equal(lambdas[["BAD"]], STARIMA_FALLBACK_LAMBDA)
  expect_true(is.finite(lambdas[["OK"]]))
})

test_that("Retrospective failure messages name the functions an error came from", {
  inner <- function() stop("object 'lambda' not found")
  e <- tryCatch(purrr::map(1:2, function(i) if (i == 2) inner()), error = identity)
  msg <- retrospective_error_message(e)
  expect_match(msg, "object 'lambda' not found", fixed = TRUE)
  expect_match(msg, "raised in:.*inner\\(\\)")
  expect_equal(retrospective_error_message(simpleError("plain")), "plain")
})

test_that("Seasonal Baseline skips a group it cannot fit instead of failing all groups", {
  d <- weekly_dates(160)
  df <- dplyr::bind_rows(
    tibble::tibble(date = d, target_group = "Good", value = round(100 + 50 * sin(seq_along(d) / 8))),
    tibble::tibble(date = d, target_group = "Zeros", value = 0)
  )
  out <- fit_process_baseline_seasonal(df, 2, c(0.5), "A")
  expect_true("Good" %in% out$target_group)
})

# One location a model can't handle no longer stops every location -------------
# (validation suite, Dec 2026: STArima and Copycat failed for all 53 US
# locations on some RSV dates because one location was too short.)

test_that("fit_groups_safely leaves out failing groups and records why", {
  out <- fit_groups_safely(c("A", "B", "C"), function(g) {
    if (g == "B") stop("needs more data")
    tibble::tibble(target_group = g, value = 1)
  })
  expect_equal(out$target_group, c("A", "C"))
  expect_equal(skipped_groups(out), c(B = "needs more data"))
  expect_error(fit_groups_safely(c("A", "B"), function(g) stop("nope ", g)), "nope A")
})

test_that("drop_invalid_forecast_groups reports skipped and invalid groups with reasons", {
  fc <- tibble::tibble(target_group = c("A", "B"), value = c(1, Inf))
  attr(fc, "skipped_groups") <- c(C = "too short")
  checked <- drop_invalid_forecast_groups(fc)
  expect_equal(checked$data$target_group, "A")
  expect_setequal(checked$dropped, c("B", "C"))
  expect_match(describe_skipped_groups(checked$reasons), "C \\(too short\\)")
  expect_match(describe_skipped_groups(checked$reasons), "B \\(missing or infinite values\\)")
})

test_that("STArima handles exactly 104 weeks and very short series", {
  set.seed(1)
  long <- tibble::tibble(date = weekly_dates(104), target_group = "Two years",
                         value = round(50 + 40 * sin(2 * pi * seq_len(104) / 52) + rnorm(104, sd = 3)))
  short <- tibble::tibble(date = weekly_dates(3), target_group = "New", value = c(0, 0, 1))
  fc <- fit_process_starima(dplyr::bind_rows(long, short), fcast_horizon = 4,
                            quantiles_needed = c(0.025, 0.5, 0.975), n_sim = 100)
  expect_setequal(unique(fc$target_group), c("Two years", "New"))
  expect_true(all(is.finite(fc$value)))
  expect_length(skipped_groups(fc), 0)
})

test_that("baselines skip groups with under 2 observed weeks and ignore missing weeks", {
  skip_if_not_installed("simplets")
  suppressPackageStartupMessages(library(simplets))
  df <- dplyr::bind_rows(
    tibble::tibble(date = weekly_dates(20), target_group = "Gappy",
                   value = c(5:14, rep(NA, 6), 20:23)),
    tibble::tibble(date = weekly_dates(1), target_group = "New", value = 3)
  )
  for (w in list(NULL, 8)) {
    fc <- fit_process_baseline_flat(df, 4, c(0.1, 0.5, 0.9), window_size = w)
    expect_equal(unique(fc$target_group), "Gappy")
    expect_true(all(is.finite(fc$value)))
    expect_equal(fc$value[fc$output_type_id == "0.5"], rep(23, 4))
    expect_match(skipped_groups(fc)[["New"]], "at least 2 weeks")
  }
})

test_that("Seasonal Baseline reports the groups it leaves out", {
  df <- dplyr::bind_rows(
    tibble::tibble(date = weekly_dates(160), target_group = "Fine", value = rpois(160, 50)),
    tibble::tibble(date = weekly_dates(6), target_group = "Short", value = 1:6)
  )
  fc <- fit_process_baseline_seasonal(df, 3, c(0.1, 0.5, 0.9), "A")
  expect_equal(unique(fc$target_group), "Fine")
  expect_match(skipped_groups(fc)[["Short"]], "needs at least 10 weeks")
})

test_that("INFLAenza gives a group that stopped reporting early its own offset", {
  # R/inla.R can't be source()d without INLA; evaluate just prep_data_inla().
  skip_if_not_installed("forcats")
  suppressPackageStartupMessages(library(forcats))
  source(test_path("../../R/validate_season_groups.R"))
  for (e in as.list(parse(test_path("../../R/inla.R")))) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("prep_data_inla"))) {
      eval(e, envir = globalenv())
    }
  }
  d <- weekly_dates(12)
  df <- dplyr::bind_rows(
    tibble::tibble(date = d, target_group = "A", value = 10, offset = 100),
    tibble::tibble(date = head(d, 8), target_group = "Stopped", value = 5, offset = 50)
  )
  prepped <- suppressMessages(prep_data_inla(df, weeks_ahead = 2))
  future <- prepped[is.na(prepped$value), ]
  expect_equal(nrow(future), 4)
  expect_false(anyNA(future$offset))
  expect_equal(future$offset[future$target_group == "Stopped"], c(50, 50))
})
