weekly <- function(from, to, groups = "A") {
  dates <- seq(as.Date(from), as.Date(to), by = "week")
  do.call(rbind, lapply(groups, function(g) data.frame(date = dates, target_group = g, value = seq_along(dates))))
}

test_that("seasons start at MMWR week 31 in the north and week 5 in the south", {
  expect_equal(season_start_week("A"), 31L)
  expect_equal(season_start_week("c"), 31L)
  expect_equal(season_start_week("E"), 5L)
  expect_equal(season_start_week(NULL), 31L)
  d <- as.Date(c("2020-07-25", "2020-08-01", "2021-01-30", "2021-02-06"))
  expect_equal(season_start_year(d, "A"), c(2019L, 2020L, 2020L, 2020L))
  expect_equal(season_start_year(d, "E"), c(2020L, 2020L, 2020L, 2021L))
  expect_equal(season_week_of(as.Date("2020-08-01"), "A"), 1L)
  expect_equal(season_label(2020L, "A"), "2020-21")
  expect_equal(season_label(2020L, "E"), "2020")
  expect_true(all(season_length_weeks(2014:2025, "A") %in% c(52L, 53L)))
})

test_that("list_data_seasons marks partial and current seasons", {
  s <- list_data_seasons(weekly("2018-01-06", "2024-09-21")$date, "A")
  expect_equal(s$label[1], "2017-18")
  expect_true(s$partial[1])
  expect_true(s$current[nrow(s)])
  expect_equal(sum(s$current), 1L)
  expect_false(any(s$partial[2:(nrow(s) - 1)]))
})

test_that("removing seasons closes the gap and keeps recent dates", {
  df <- weekly("2018-01-06", "2024-09-21", groups = c("A", "B"))
  out <- remove_seasons(df, c(2020L, 2021L), "A")
  removed <- season_start_year(df$date, "A") %in% c(2020L, 2021L)
  expect_equal(nrow(out), sum(!removed))
  for (g in c("A", "B")) {
    d <- sort(out$date[out$target_group == g])
    expect_true(all(diff(d) == 7))
    expect_false(anyDuplicated(d) > 0)
  }
  expect_equal(max(out$date), max(df$date))
  # Rows after the removed seasons keep their real dates and values.
  recent <- df$date >= as.Date("2022-07-31")
  expect_equal(out$date[out$date >= as.Date("2022-07-31")], df$date[recent])
  # Values are carried with their rows, in order.
  expect_equal(out$value[out$target_group == "A"], df$value[df$target_group == "A" & !removed])
  # Each moved week stays within one week of its position in the season.
  drift <- season_week_of(out$date, "A") - season_week_of(df$date[!removed], "A")
  expect_true(all(drift %in% c(-52, -51, -1, 0, 1, 51, 52)))
  expect_lte(mean(abs(drift) > 1), 0.01)
  expect_equal(attr(out, "removed_seasons"), c(2020L, 2021L))
})

test_that("non-adjacent seasons and southern zones work", {
  df <- weekly("2016-02-06", "2025-03-01")
  out <- remove_seasons(df, c(2017L, 2020L), "E")
  expect_true(all(diff(sort(out$date)) == 7))
  expect_equal(max(out$date), max(df$date))
  expect_equal(nrow(attr(out, "season_joins")), 2L)
})

test_that("the current season and seasons without data are never removed", {
  df <- weekly("2021-08-07", "2024-09-21")
  current <- season_start_year(max(df$date), "A")
  expect_identical(remove_seasons(df, current, "A"), df)
  expect_identical(remove_seasons(df, 2010L, "A"), df)
  expect_identical(remove_seasons(df, integer(), "A"), df)
})

test_that("joins report the jump against the usual week-to-week change", {
  df <- weekly("2018-08-04", "2023-09-30")
  df$value <- 100
  df$value[df$date >= as.Date("2021-08-07")] <- 500
  out <- remove_seasons(df, 2020L, "A")
  joins <- attr(out, "season_joins")
  expect_equal(nrow(joins), 1L)
  expect_equal(joins$before, 100)
  expect_equal(joins$after, 500)
  expect_gt(joins$ratio, 4)
  expect_equal(joins$join_date, as.Date("2021-08-07"))
})

test_that("get_fcast_data removes seasons after dropping recent weeks", {
  df <- weekly("2018-01-06", "2024-09-21")
  out <- get_fcast_data(df, as.Date("2024-09-25"), "2 week", excluded_seasons = 2020L, zone = "A")
  expect_equal(max(out$date), as.Date("2024-09-07"))
  expect_equal(nrow(out), sum(df$date <= as.Date("2024-09-07")) - sum(season_start_year(df$date, "A") == 2020L))
  expect_equal(attr(out, "removed_seasons"), 2020L)
})

test_that("forecast warnings report large jumps at season joins", {
  df <- weekly("2018-08-04", "2023-09-30")
  df$value <- 100
  df$value[df$date >= as.Date("2021-08-07")] <- 500
  train <- remove_seasons(df, 2020L, "A")
  fc <- data.frame(model = "M1", reference_date = max(df$date) + 7, horizon = 1, target_group = "A",
                   output_type = "quantile", output_type_id = c("0.025", "0.5", "0.975"), value = c(450, 500, 550))
  w <- forecast_warnings(fc, train)
  expect_true(any(grepl("Leaving out seasons joined data", w$message)))
})

test_that("comparison safeguards record and compare excluded seasons", {
  dir <- tempfile("sg-"); dir.create(dir)
  write_retrospective_safeguards(dir, list(growth_cap = TRUE, excluded_seasons = c(2021L, 2020L)))
  sg <- read_retrospective_safeguards(read_retrospective_metadata_file(file.path(dir, "retrospective_run_settings.csv")))
  expect_equal(sg$excluded_seasons, c(2020L, 2021L))
  expect_true(sg$growth_cap)
  expect_true(retrospective_safeguards_match(sg, list(growth_cap = TRUE, excluded_seasons = c(2020L, 2021L))))
  expect_false(retrospective_safeguards_match(sg, list(growth_cap = TRUE, excluded_seasons = 2020L)))
  # Older saves with a start date never match (rerun fresh).
  legacy <- list(growth_cap = TRUE, excluded_seasons = integer(), data_start_date = as.Date("2022-01-01"))
  expect_false(retrospective_safeguards_match(legacy, list(growth_cap = TRUE, excluded_seasons = integer())))
  expect_equal(retrospective_reference_season(as.Date("2021-08-14"), "A"), 2021L)
})
