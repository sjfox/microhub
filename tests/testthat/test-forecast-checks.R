make_history <- function(weeks = 156, groups = c("A", "B")) {
  dates <- as.Date("2022-01-01") + 7 * (seq_len(weeks) - 1)
  do.call(rbind, lapply(groups, function(g) {
    data.frame(date = dates, target_group = g,
               value = round(100 + 80 * sin(2 * pi * seq_len(weeks) / 52) + seq_len(weeks) %% 7))
  }))
}

make_forecast <- function(values_by_h, group = "A") {
  q <- c(0.025, 0.5, 0.975)
  do.call(rbind, lapply(seq_along(values_by_h), function(h) {
    data.frame(horizon = h, target_group = group, output_type = "quantile",
               output_type_id = as.character(q), value = values_by_h[[h]])
  }))
}

test_that("growth cap ratios are monotone and at least 1", {
  r <- growth_cap_ratios(make_history(), 4)
  expect_length(r, 4)
  expect_true(all(r >= 1))
  expect_true(all(diff(r) >= 0))
})

test_that("growth cap lowers absurd upper tails and keeps quantiles ordered", {
  hist <- make_history()
  fc <- make_forecast(list(c(50, 100, 1e6), c(50, 100, 1e6)))
  capped <- apply_growth_cap(fc, hist, "count")
  expect_lt(max(capped$value), 1e6)
  expect_gt(attr(capped, "capped_rows"), 0)
  by_h <- split(capped$value, capped$horizon)
  expect_true(all(vapply(by_h, function(v) all(diff(v) >= 0), logical(1))))
  # Reasonable forecasts pass through unchanged.
  last_a <- hist$value[hist$target_group == "A" & hist$date == max(hist$date)]
  ok <- make_forecast(list(c(0.8, 1, 1.05) * last_a))
  expect_equal(apply_growth_cap(ok, hist, "count")$value, ok$value)
})

test_that("growth cap does nothing without enough history", {
  short <- make_history(weeks = 5)
  fc <- make_forecast(list(c(1, 2, 1e6)))
  expect_equal(apply_growth_cap(fc, short, "count")$value, fc$value)
})

test_that("growth cap keeps proportions within 0-1", {
  hist <- make_history()
  hist$value <- hist$value / 1000
  fc <- make_forecast(list(c(0.01, 0.1, 5)))
  expect_lte(max(apply_growth_cap(fc, hist, "proportion")$value), 1)
})

test_that("forecast warnings flag wide ranges, stale data and disagreement", {
  hist <- make_history()
  last <- max(hist$date)
  mk <- function(model, med, hi, ref = last + 7) {
    fc <- make_forecast(list(c(med / 2, med, hi)))
    fc$model <- model
    fc$reference_date <- ref
    fc
  }
  quiet <- forecast_warnings(rbind(mk("M1", 100, 150), mk("M2", 110, 160)), hist)
  expect_equal(nrow(quiet[quiet$target_group == "A", ]), 0)
  noisy <- forecast_warnings(rbind(mk("M1", 100, 1e5), mk("M2", 1000, 2000)), hist)
  expect_true(any(grepl("times the latest value", noisy$message)))
  expect_true(any(grepl("Models disagree", noisy$message)))
  stale <- forecast_warnings(mk("M1", 100, 150, ref = last + 35), hist)
  expect_true(any(grepl("weeks before the forecast date", stale$message)))
})

test_that("a latest week far below the previous weeks is flagged as possibly incomplete", {
  d <- seq(as.Date("2026-01-03"), by = "week", length.out = 10)
  data_df <- tibble::tibble(date = d, target_group = "Overall", value = c(rep(400, 9), 60))
  fc <- tibble::tibble(model = "Ensemble", reference_date = max(d) + 7, horizon = 0,
                       target_group = "Overall", output_type = "quantile",
                       output_type_id = c("0.025", "0.5", "0.975"), value = c(40, 60, 90))
  w <- forecast_warnings(fc, data_df)
  expect_true(any(grepl("still being reported", w$message)))
  data_df$value[10] <- 380
  expect_false(any(grepl("still being reported", forecast_warnings(fc, data_df)$message)))
})
