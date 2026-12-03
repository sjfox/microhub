test_that("STArima returns quantile forecasts for each target group", {
  set.seed(123)
  dates <- seq.Date(as.Date("2020-01-04"), by = "week", length.out = 120)
  example <- tidyr::expand_grid(
    date = dates,
    target_group = c("Overall", "Ages 0-4")
  ) |>
    dplyr::mutate(
      week = as.integer(format(date, "%U")),
      value = pmax(
        0,
        10 + 5 * sin(2 * pi * week / 52) +
          dplyr::if_else(target_group == "Overall", 4, 0) +
          stats::rnorm(dplyr::n(), sd = 1)
      )
    ) |>
    dplyr::select(date, target_group, value)

  result <- fit_process_starima(
    clean_data = example,
    fcast_horizon = 4,
    quantiles_needed = c(0.025, 0.5, 0.975),
    n_sim = 100
  )

  expect_named(
    result,
    c("horizon", "target_group", "output_type", "output_type_id", "value")
  )
  expect_equal(sort(unique(result$horizon)), 1:4)
  expect_equal(sort(unique(result$target_group)), c("Ages 0-4", "Overall"))
  expect_equal(sort(unique(result$output_type_id)), c("0.025", "0.5", "0.975"))
  expect_true(all(result$value >= 0))
})

test_that("STArima falls back to ARIMA when fewer than 104 weeks are available", {
  set.seed(456)
  dates <- seq.Date(as.Date("2023-01-07"), by = "week", length.out = 40)
  example <- tibble::tibble(
    date = dates,
    target_group = "Overall",
    value = pmax(0, 8 + stats::rnorm(length(dates), sd = 1))
  )

  result <- fit_process_starima(
    clean_data = example,
    fcast_horizon = 4,
    quantiles_needed = c(0.025, 0.5, 0.975),
    n_sim = 100
  )

  expect_equal(sort(unique(result$horizon)), 1:4)
  expect_equal(unique(result$target_group), "Overall")
  expect_equal(sort(unique(result$output_type_id)), c("0.025", "0.5", "0.975"))
  expect_true(all(result$value >= 0))
})

test_that("STArima returns flat forecasts for flat short histories", {
  dates <- seq.Date(as.Date("2024-01-06"), by = "week", length.out = 20)
  example <- tibble::tibble(
    date = dates,
    target_group = "Overall",
    value = 5
  )

  result <- fit_process_starima(
    clean_data = example,
    fcast_horizon = 4,
    quantiles_needed = c(0.025, 0.5, 0.975),
    n_sim = 100
  )

  expect_equal(unique(result$value), 5)
})

starima_seasonal_example <- function(n = 160, seed = 789) {
  set.seed(seed)
  dates <- seq.Date(as.Date("2020-01-04"), by = "week", length.out = n)
  tibble::tibble(
    date = dates,
    target_group = "Overall",
    value = pmax(0, 20 + 8 * sin(2 * pi * seq_along(dates) / 52) + stats::rnorm(length(dates)))
  )
}

test_that("STArima fits a Fourier seasonal model with K = 3 by default", {
  train <- starima_as_tsibble(starima_seasonal_example())

  sims <- starima_simulate_one_group(train, lambda = 1, h = 5, n_sims = 20)
  expect_equal(attr(sims, "starima_spec"), "seasonal")
  expect_equal(attr(sims, "fourier_k"), 3L)

  sims2 <- starima_simulate_one_group(train, lambda = 1, h = 5, n_sims = 20, fourier_k = "2")
  expect_equal(attr(sims2, "fourier_k"), 2L)
})

test_that("STArima's auto setting chooses K for each group", {
  train <- starima_as_tsibble(starima_seasonal_example())
  sims <- starima_simulate_one_group(train, lambda = 1, h = 5, n_sims = 20, fourier_k = "auto")
  expect_equal(attr(sims, "starima_spec"), "seasonal")
  expect_true(attr(sims, "fourier_k") %in% 1:6)
})

test_that("STArima uses a plain ARIMA without two full years of data", {
  train <- starima_as_tsibble(starima_seasonal_example(n = 104))
  sims <- starima_simulate_one_group(train, lambda = 1, h = 5, n_sims = 20)
  expect_equal(attr(sims, "starima_spec"), "arima")
})

test_that("STArima rejects Fourier settings outside 1-6 or auto", {
  expect_equal(starima_fourier_k(NULL), 3L)
  expect_equal(starima_fourier_k("AUTO"), "auto")
  expect_error(starima_fourier_k(0), "1-6")
  expect_error(starima_fourier_k("seven"), "1-6")
})

test_that("STArima returns sorted quantiles without warnings for any horizon", {
  example <- starima_seasonal_example(seed = 101)
  for (k in list(3L, "auto")) {
    expect_no_warning(
      result <- fit_process_starima(example, fcast_horizon = 5, quantiles_needed = c(0.025, 0.5, 0.975),
                                    fourier_k = k, n_sim = 50)
    )
    expect_equal(sort(unique(result$horizon)), 1:5)
    expect_false(is.unsorted(result$value[result$horizon == 5]))
  }
})

test_that("STArima's Fourier setting is a retrospective parameter", {
  specs <- retrospective_parameter_specs()$starima
  expect_equal(specs$fourier_k$default, "3")
  expect_equal(retrospective_validate_model_params("starima", list(fourier_k = "auto"))$fourier_k, "auto")
  expect_error(retrospective_validate_model_params("starima", list(fourier_k = "9")), "must be one of")
})
