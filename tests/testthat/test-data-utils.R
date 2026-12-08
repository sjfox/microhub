test_that("read_raw_data preserves optional population data", {
  csv_path <- withr::local_tempfile(fileext = ".csv")

  writeLines(
    c(
      "date,target_group,value,population",
      "2024-01-03,Overall,10,1000",
      "2024-01-10,Overall,12,1000"
    ),
    csv_path
  )

  result <- read_raw_data(csv_path)

  expect_true("population" %in% names(result))
  expect_equal(result$population, c(1000, 1000))
  expect_s3_class(result$date, "Date")
})

test_that("country_from_upload_filename detects countries from upload names", {
  epizone_data <- tibble(
    COUNTRY = c("Brazil", "Chile", "United Kingdom", "Kingdom", "Paraguay"),
    epi_zone = c("C", "D", "A", "B", "E")
  )

  expect_equal(
    country_from_upload_filename("2026-04-08_Chile.csv", epizone_data),
    "Chile"
  )
  expect_equal(
    country_from_upload_filename("brazil-output.csv", epizone_data),
    "Brazil"
  )
  expect_equal(
    country_from_upload_filename("my_United Kingdom_data.csv", epizone_data),
    "United Kingdom"
  )
  expect_equal(
    country_from_upload_filename("my-surveillance-data.csv", epizone_data),
    "Paraguay"
  )
  expect_equal(
    country_from_upload_filename("my_United Kingdom_data.csv", epizone_data),
    "United Kingdom"
  )
})

test_that("format_forecasts can retain only non-negative horizons", {
  forecast_df <- tibble(
    horizon = c(1, 2, 3),
    target_group = rep("Overall", 3),
    output_type = rep("quantile", 3),
    output_type_id = c("0.025", "0.5", "0.975"),
    value = c(10, 12, 14)
  )

  data_df <- tibble(
    date = as.Date(c("2024-01-03", "2024-01-10", "2024-01-17")),
    target_group = "Overall",
    value = c(7, 8, 9)
  )

  result <- format_forecasts(
    forecast_df = forecast_df,
    model_name = "Example Model",
    data_df = data_df,
    data_to_drop = "0 weeks",
    forecast_date = as.Date("2024-01-10"),
    forecast_output = "horizon_gte_0"
  )

  expect_true(all(result$horizon >= 0))
  expect_equal(unique(result$model), "Example Model")
})

test_that("check_weekly_upload checks a file the same way for both workflows", {
  dates <- format(as.Date("2025-01-04") + 7 * (0:9))
  write_tmp <- function(df) { f <- tempfile(fileext = ".csv"); readr::write_csv(df, f); f }

  counts <- check_weekly_upload(write_tmp(data.frame(date = dates, target_group = "A", value = 1:10 * 10)))
  expect_true(counts$ok)
  expect_identical(counts$data_type, "count")
  expect_equal(nrow(counts$data), 10)
  expect_false(counts$has_groups)

  props <- check_weekly_upload(write_tmp(data.frame(date = dates, target_group = "A", value = (1:10) / 20)))
  expect_true(props$ok)
  expect_identical(props$data_type, "proportion")

  bad <- check_weekly_upload(write_tmp(data.frame(date = dates, target_group = "A", amount = 1:10)))
  expect_false(bad$ok)
  expect_null(bad$data)
  expect_match(bad$errors, "Missing columns: value")

  # Several datasets: each gets its own type, and datasets of proportions
  # are accepted (they were once checked as counts and refused).
  grouped <- data.frame(retrospective_group = rep(c("x", "y"), each = 10), date = rep(dates, 2), target_group = "A",
                        value = c((1:10) / 20, (1:10) / 30))
  g <- check_weekly_upload(write_tmp(grouped), group_col = "retrospective_group")
  expect_true(g$ok)
  expect_true(g$has_groups)
  expect_identical(g$group_data_type, list(x = "proportion", y = "proportion"))
})

test_that("data_type_errors checks values against one type or one per dataset", {
  df <- data.frame(retrospective_group = c("x", "x", "y", "y"), value = c(0.2, 0.4, 5, 7))
  expect_length(data_type_errors(df, "count"), 0)
  expect_match(data_type_errors(df, "proportion"), "outside the 0-1 range")
  expect_length(data_type_errors(df, list(x = "proportion", y = "count"), "retrospective_group"), 0)
  expect_match(data_type_errors(df, list(x = "proportion", y = "proportion"), "retrospective_group"),
               "Dataset \"y\": .*outside the 0-1 range")
})
