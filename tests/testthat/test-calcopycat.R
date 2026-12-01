source(test_path("../../R/CalCopycat.R"))

# Helpers =======================================================================

## Seasonal weekly series (several years) for end-to-end tests.
calcopycat_seasonal_df <- function(groups = c("A", "B", "C"),
                                   start = as.Date("2019-09-07"),
                                   end = as.Date("2024-03-02"),
                                   proportion = FALSE) {
  dates <- seq(start, end, by = "week")
  set.seed(11)
  bind_rows(lapply(seq_along(groups), function(i) {
    phase <- as.numeric(dates - as.Date("2019-12-28")) / 365.25 * 2 * pi
    base <- exp(1.5 * cos(phase + 0.2 * i))
    value <- if (proportion) {
      pmin(0.97, 0.3 * base * (1 + 0.05 * rnorm(length(dates))))
    } else {
      round(20 * i * base * (1 + 0.1 * rnorm(length(dates))))
    }
    tibble(date = dates, target_group = groups[[i]], value = pmax(value, 0))
  }))
}

## A flat series of `value` on weekly dates ending at `end`, with a growth column.
flat_series <- function(group, end, n, value = 100) {
  tibble(
    date = seq(end - 7 * (n - 1), end, by = "week"),
    target_group = group,
    value = value
  )
}

add_growth <- function(df) {
  df |>
    group_by(target_group) |>
    arrange(date, .by_group = TRUE) |>
    mutate(growth = log(lead(value) / value)) |>
    ungroup()
}

# Calendar anchors ==============================================================

test_that("calendar anchors use round(52.1775 * k) weeks; weeks52 uses 52 * k", {
  latest <- as.Date("2024-01-06")
  curr <- add_growth(flat_series("now", latest, 8))

  ## Candidate history around 5 years back: flat at 100, doubling between the
  ## week 260 weeks back and 259 weeks back. The calendar anchor (261 weeks
  ## back) has a window of flat growth and a next-week growth of log(2); the
  ## old 52-week anchor (260 weeks back) has next-week growth 0.
  i_date <- latest - 7 * 261
  hist <- tibble(date = seq(latest - 7 * 280, latest - 7 * 250, by = "week"), target_group = "hist") |>
    mutate(value = ifelse(date >= i_date + 14, 200, 100))
  db <- add_growth(hist)

  expect_equal(round(52.1775 * 5), 261)

  cal <- calcopycat_fxn(curr, db, forecast_horizon = 1, recent_weeks_touse = 4,
                        nsamps = 200, resp_week_range = 0, anchor = "calendar")
  old <- calcopycat_fxn(curr, db, forecast_horizon = 1, recent_weeks_touse = 4,
                        nsamps = 200, resp_week_range = 0, anchor = "weeks52")

  expect_equal(median(cal$forecast), 200, tolerance = 0.05)
  expect_equal(median(old$forecast), 100, tolerance = 0.05)
  expect_error(calcopycat_fxn(curr, db, anchor = "bogus"), "unknown anchor")
})

# Level matching ================================================================

test_that("the level term moves weight toward analogs at the same level", {
  latest <- as.Date("2023-11-04")
  curr <- add_growth(flat_series("now", latest, 8)) |> mutate(level = 0)

  ## Two perfect growth matches at the 1-year anchor: "same" is at the same
  ## normalised level as now and doubles next week; "low" is far below its
  ## typical peak and stays flat.
  anchor <- latest - 7 * 52
  same <- flat_series("same", anchor + 7 * 3, 12) |>
    mutate(value = ifelse(date >= anchor + 14, 200, 100), level = 0)
  low <- flat_series("low", anchor + 7 * 3, 12) |> mutate(level = -3)
  db <- add_growth(bind_rows(same, low))

  set.seed(3)
  with_level <- calcopycat_fxn(curr, db, forecast_horizon = 1, recent_weeks_touse = 4,
                               nsamps = 1000, resp_week_range = 0, level_factor = 0.25)
  set.seed(3)
  without <- calcopycat_fxn(curr, db, forecast_horizon = 1, recent_weeks_touse = 4,
                            nsamps = 1000, resp_week_range = 0, level_factor = NULL)

  share_doubling <- function(x) mean(x$forecast > 150)
  expect_gt(share_doubling(with_level), 0.97)
  expect_gt(share_doubling(without), 0.35)
  expect_lt(share_doubling(without), 0.65)
})

test_that("level scales use earlier seasons only and are NA without one", {
  series <- tibble(
    target_group = c(rep("old", 4), "new"),
    date = as.Date(c("2021-12-01", "2022-12-01", "2023-01-01", "2023-11-01", "2023-11-01")),
    value = c(10, 30, 50, 999, 5)
  )
  scales <- calcopycat_level_scales(series, as.Date("2023-11-01"))
  expect_equal(scales$scale[scales$target_group == "old"], mean(c(10, 50)))
  expect_true(is.na(scales$scale[scales$target_group == "new"]))
})

test_that("level matching changes forecasts end to end and can be turned off", {
  df <- calcopycat_seasonal_df()
  q <- c(0.1, 0.5, 0.9)
  on  <- fit_process_calcopycat(df, 3, q, nsamps = 300, level_matching = TRUE)
  off <- fit_process_calcopycat(df, 3, q, nsamps = 300, level_matching = FALSE)
  expect_equal(dim(on), dim(off))
  expect_false(isTRUE(all.equal(on$value, off$value)))
})

test_that("a group with no earlier season falls back to growth-only matching", {
  df <- calcopycat_seasonal_df(groups = c("A", "B"))
  ## "New" only has data from the current season (starts 2023-10-07).
  new <- df |> filter(target_group == "A", date >= as.Date("2023-10-07")) |>
    mutate(target_group = "New")
  out <- fit_process_calcopycat(bind_rows(df, new), 2, c(0.25, 0.5, 0.75),
                                nsamps = 200, share_groups = TRUE)
  expect_true(all(c("A", "B", "New") %in% out$target_group))
  expect_true(all(is.finite(out$value)))
})

test_that("short (one prior season) data still runs; no-history data fails clearly", {
  df <- calcopycat_seasonal_df(groups = "A", start = as.Date("2022-10-01"), end = as.Date("2023-12-02"))
  out <- fit_process_calcopycat(df, 2, c(0.1, 0.5, 0.9), nsamps = 200)
  expect_equal(nrow(out), 2 * 3)
  expect_true(all(is.finite(out$value)))

  one_season <- calcopycat_seasonal_df(groups = "A", start = as.Date("2023-09-02"), end = as.Date("2024-03-02"))
  expect_error(fit_process_calcopycat(one_season, 2, c(0.1, 0.5, 0.9), nsamps = 50),
               "no historical analogs")
})

test_that("a group without analogs is left out, not fatal for the other groups", {
  df <- dplyr::bind_rows(
    calcopycat_seasonal_df(groups = c("A", "B")),
    flat_series("New", as.Date("2024-03-02"), 1, value = 10)
  )
  out <- fit_process_calcopycat(df, 2, c(0.1, 0.5, 0.9), nsamps = 200)
  expect_setequal(unique(out$target_group), c("A", "B"))
  expect_true(all(is.finite(out$value)))
  expect_named(skipped_groups(out), "New")
})

# Gaps ==========================================================================

test_that("missing weeks become explicit NA rows with NA growth", {
  df <- tibble(
    date = as.Date(c("2023-01-07", "2023-01-14", "2023-01-28", "2023-02-04", "2023-02-11")),
    target_group = "A",
    value = c(1, 2, 4, NA, 16)
  )
  s <- calcopycat_series(df, shift = 0)
  expect_equal(s$date, seq(as.Date("2023-01-07"), as.Date("2023-02-11"), by = "week"))
  expect_true(is.na(s$value[s$date == as.Date("2023-01-21")]))
  ## growth into and out of each missing week is NA
  expect_equal(is.na(s$growth), c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE))
})

test_that("no candidate window may span a missing week", {
  set.seed(1)
  curr <- add_growth(tibble(
    date = as.Date(c("2023-10-08", "2023-10-15", "2023-10-22", "2023-10-29", "2023-11-05")),
    target_group = "Overall",
    value = c(10, 11, 12, 13, 14)
  ))
  hist_close <- tibble(
    date = as.Date(c("2022-10-09", "2022-10-16", "2022-10-23", "2022-10-30", "2022-11-06", "2022-11-13", "2022-11-20")),
    target_group = "hist_close",
    value = c(10, 11, 12, 13, 14, 15, 16)
  )
  ## A perfect match on consecutive ROWS, but 2022-10-09 is missing, so its
  ## window really spans 5 weeks; its future explodes.
  hist_gap <- tibble(
    date = as.Date(c("2022-10-02", "2022-10-16", "2022-10-23", "2022-10-30", "2022-11-06", "2022-11-13", "2022-11-20")),
    target_group = "hist_gap",
    value = c(11, 12, 13, 14, 100, 200, 400)
  )

  ## Without gap handling (growth between consecutive rows) hist_gap leaks in.
  naive <- calcopycat_fxn(curr, add_growth(bind_rows(hist_close, hist_gap)),
                          forecast_horizon = 1, recent_weeks_touse = 3,
                          nsamps = 500, resp_week_range = 2)
  expect_true(any(naive$forecast > 50))

  db <- calcopycat_series(bind_rows(hist_close, hist_gap), shift = 0)
  fc <- calcopycat_fxn(curr, db, forecast_horizon = 1, recent_weeks_touse = 3,
                       nsamps = 500, resp_week_range = 2)
  expect_false(any(fc$forecast > 50))
})

test_that("fit_process_calcopycat runs with missing weeks and NA values", {
  df <- calcopycat_seasonal_df(groups = c("A", "B"))
  df <- df[-c(40, 41, 120), ]
  df$value[200] <- NA
  out <- fit_process_calcopycat(df, 3, c(0.1, 0.5, 0.9), nsamps = 200)
  expect_equal(nrow(out), 2 * 3 * 3)
  expect_true(all(is.finite(out$value)))
})

# Output ========================================================================

test_that("output has MicroHub's quantile format with monotone quantiles", {
  df <- calcopycat_seasonal_df()
  q <- c(0.025, 0.1, 0.25, 0.5, 0.75, 0.9, 0.975)
  out <- fit_process_calcopycat(df, 4, q, nsamps = 500)

  expect_named(out, c("horizon", "target_group", "output_type", "output_type_id", "value"))
  expect_equal(nrow(out), 3 * 4 * length(q))
  expect_true(all(out$output_type == "quantile"))
  expect_type(out$output_type_id, "character")
  expect_setequal(as.numeric(unique(out$output_type_id)), q)
  expect_true(all(out$value >= 0))

  monotone <- out |>
    group_by(target_group, horizon) |>
    arrange(as.numeric(output_type_id), .by_group = TRUE) |>
    summarise(ok = all(diff(value) >= 0), .groups = "drop")
  expect_true(all(monotone$ok))
})

test_that("proportion forecasts stay in [0, 1]", {
  df <- calcopycat_seasonal_df(proportion = TRUE)
  expect_true(max(df$value) > 0.9)
  out <- fit_process_calcopycat(df, 4, c(0.01, 0.5, 0.99), nsamps = 500, data_type = "proportion")
  expect_true(all(out$value >= 0 & out$value <= 1))
  expect_true(all(is.finite(out$value)))
})

test_that("forecasts are reproducible and leave the global RNG alone", {
  df <- calcopycat_seasonal_df(groups = c("A", "B"))
  set.seed(99)
  before <- runif(1)
  set.seed(99)
  a <- fit_process_calcopycat(df, 2, c(0.1, 0.5, 0.9), nsamps = 200)
  after <- runif(1)
  b <- fit_process_calcopycat(df, 2, c(0.1, 0.5, 0.9), nsamps = 200)
  expect_identical(a, b)
  expect_equal(before, after)
})

test_that("old behaviour stays available through the new arguments", {
  df <- calcopycat_seasonal_df()
  out <- fit_process_calcopycat(df, 3, c(0.1, 0.5, 0.9), 12, 300, 2, TRUE, "count",
                                level_matching = FALSE, anchor = "weeks52", seed = NULL)
  expect_equal(nrow(out), 3 * 3 * 3)
})
