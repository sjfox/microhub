test_that("plot_forecasts returns a ggplot for current app-shaped data", {
  weekly_dates <- seq.Date(as.Date("2024-01-03"), by = "1 week", length.out = 8)

  data_df <- tibble(
    date = c(weekly_dates - weeks(52), weekly_dates),
    target_group = "Overall",
    value = c(8, 9, 10, 11, 9, 8, 7, 6, 10, 11, 12, 13, 14, 15, 16, 17),
    dropped_week = FALSE
  )

  forecast_dates <- seq.Date(max(weekly_dates) + weeks(1), by = "1 week", length.out = 2)
  quantiles <- c("0.025", "0.25", "0.5", "0.75", "0.975")
  forecast_values <- c(14, 15, 16, 17, 18, 15, 16, 17, 18, 19)

  forecast_df <- tibble(
    target_group = "Overall",
    target_end_date = rep(forecast_dates, each = length(quantiles)),
    horizon = rep(c(0, 1), each = length(quantiles)),
    output_type = "quantile",
    output_type_id = rep(quantiles, times = 2),
    value = forecast_values
  )

  plot_obj <- plot_forecasts(
    target_name = "Overall",
    forecast_df = forecast_df,
    data_df = data_df,
    seasonality = "E"
  )

  expect_s3_class(plot_obj, "ggplot")
})

test_that("plot_forecasts has the model name as title and a colour legend", {
  weekly_dates <- seq.Date(as.Date("2024-01-06"), by = "1 week", length.out = 60)
  data_df <- tibble(date = weekly_dates, target_group = "Overall", value = seq_along(weekly_dates),
                    dropped_week = FALSE)
  quantiles <- c("0.025", "0.25", "0.5", "0.75", "0.975")
  forecast_df <- tidyr::expand_grid(target_group = "Overall", horizon = 0:1, output_type_id = quantiles) |>
    mutate(target_end_date = max(weekly_dates) + lubridate::weeks(horizon + 1L), output_type = "quantile",
           value = 50 + horizon + match(output_type_id, quantiles))

  legend_labels <- function(p) {
    b <- ggplot_build(p)$plot$scales
    list(colour = b$get_scales("colour")$get_labels(), fill = b$get_scales("fill")$get_labels(),
         linetype = b$get_scales("linetype")$get_labels())
  }

  p <- plot_forecasts(forecast_df, data_df, seasonality = "E", title = "Copycat", subtitle = "Dataset: A.")
  expect_identical(p$labels$title, "Copycat")
  expect_identical(p$labels$subtitle, "Dataset: A.")
  expect_identical(p$theme$legend.position, "bottom")
  labs <- legend_labels(p)
  expect_identical(labs$colour, c("Reported data", "Same weeks last year"))
  expect_identical(labs$fill, c("Most likely value", "50% likely range", "95% likely range"))
  expect_identical(labs$linetype, labs$fill)

  data_df$dropped_week[nrow(data_df)] <- TRUE
  p <- plot_forecasts(forecast_df, data_df, seasonality = "E", title = "Copycat")
  expect_identical(legend_labels(p)$colour, c("Reported data", "Same weeks last year", "Omitted"))
  expect_null(p$labels$subtitle)
  png(tempfile(fileext = ".png")); on.exit(dev.off())
  expect_silent(print(p))
})

test_that("plot_forecasts facets target groups and limits recent comparison data", {
  groups <- paste("Group", 1:5)
  data_dates <- seq.Date(as.Date("2024-01-06"), by = "1 week", length.out = 130)
  data_df <- tidyr::expand_grid(
    date = data_dates,
    target_group = groups
  ) |>
    mutate(
      value = dplyr::row_number(),
      dropped_week = FALSE
    )

  reference_date <- max(data_dates)
  forecast_dates <- reference_date + lubridate::weeks(1:4)
  quantiles <- c("0.025", "0.25", "0.5", "0.75", "0.975")
  forecast_df <- tidyr::expand_grid(
    target_group = groups,
    horizon = 0:3,
    output_type_id = quantiles
  ) |>
    mutate(
      target_end_date = forecast_dates[horizon + 1L],
      output_type = "quantile",
      value = 100 + horizon + match(output_type_id, quantiles)
    )

  plot_obj <- plot_forecasts(
    forecast_df = forecast_df,
    data_df = data_df,
    seasonality = "E"
  )

  current_points <- plot_obj$layers[[5]]$data
  prior_year_points <- plot_obj$layers[[4]]$data

  expect_s3_class(plot_obj, "ggplot")
  expect_equal(plot_obj$facet$params$ncol, 3)
  expect_equal(
    current_points |>
      count(target_group) |>
      pull(n),
    rep(8L, length(groups))
  )
  expect_true(all(prior_year_points$date >= min(current_points$date)))
  expect_true(all(prior_year_points$date <= max(forecast_dates)))
})

test_that("plot_forecasts keeps December observations and prior-year comparison in early January", {
  data_dates <- seq.Date(as.Date("2024-11-09"), as.Date("2026-01-03"), by = "1 week")
  data_df <- tibble(
    date = data_dates,
    target_group = "Overall",
    value = seq_along(data_dates),
    dropped_week = FALSE
  )

  forecast_dates <- as.Date("2026-01-10") + lubridate::weeks(0:3)
  quantiles <- c("0.025", "0.25", "0.5", "0.75", "0.975")
  forecast_df <- tidyr::expand_grid(
    target_group = "Overall",
    horizon = 0:3,
    output_type_id = quantiles
  ) |>
    mutate(
      target_end_date = forecast_dates[horizon + 1L],
      output_type = "quantile",
      value = 100 + horizon + match(output_type_id, quantiles)
    )

  plot_obj <- plot_forecasts(
    forecast_df = forecast_df,
    data_df = data_df,
    seasonality = "E"
  )

  current_points <- plot_obj$layers[[5]]$data
  prior_year_points <- plot_obj$layers[[4]]$data

  expect_equal(nrow(current_points), 8L)
  expect_true(any(lubridate::month(current_points$date) == 12L))
  expect_true(any(lubridate::year(prior_year_points$date - lubridate::weeks(52)) == 2024L))
  expect_true(any(lubridate::year(prior_year_points$date - lubridate::weeks(52)) == 2025L))
  expect_true(all(prior_year_points$date >= min(current_points$date)))
  expect_true(all(prior_year_points$date <= max(forecast_dates)))
})

test_that("uploaded respiratory season plot mutes history and highlights current season", {
  raw_data <- tibble(
    date = seq.Date(as.Date("2024-01-06"), by = "1 week", length.out = 120),
    target_group = "Overall",
    value = seq_len(120)
  )

  plot_obj <- plot_uploaded_resp_season_series(
    raw_data = raw_data,
    forecast_date = max(raw_data$date),
    seasonality = "E",
    data_to_drop = "0 weeks"
  )

  built <- ggplot_build(plot_obj)

  expect_s3_class(plot_obj, "ggplot")
  expect_equal(unique(built$data[[1]]$colour), "#B8C0CC")
  expect_equal(unique(built$data[[3]]$colour), "#002454")
})

test_that("uploaded respiratory season plot highlights dropped weeks", {
  raw_data <- tibble(
    date = seq.Date(as.Date("2024-01-06"), by = "1 week", length.out = 120),
    target_group = "Overall",
    value = seq_len(120)
  )

  plot_obj <- plot_uploaded_resp_season_series(
    raw_data = raw_data,
    forecast_date = max(raw_data$date),
    seasonality = "E",
    data_to_drop = "2 week"
  )

  built <- ggplot_build(plot_obj)

  expect_equal(unique(built$data[[5]]$colour), "#D94841")
  expect_equal(nrow(built$data[[5]]), 2)
})

test_that("uploaded data plots can show one selected target group", {
  raw_data <- tidyr::expand_grid(
    date = seq.Date(as.Date("2024-01-06"), by = "1 week", length.out = 120),
    target_group = c("Overall", "Adult")
  ) |>
    mutate(value = dplyr::row_number())

  time_plot <- plot_uploaded_time_series(
    raw_data = raw_data,
    forecast_date = max(raw_data$date),
    data_to_drop = "0 weeks",
    target_group = "Adult"
  )
  season_plot <- plot_uploaded_resp_season_series(
    raw_data = raw_data,
    forecast_date = max(raw_data$date),
    seasonality = "E",
    data_to_drop = "0 weeks",
    target_group = "Adult"
  )

  expect_equal(unique(time_plot$data$target_group), "Adult")
  expect_equal(unique(season_plot$data$target_group), "Adult")
  expect_s3_class(time_plot$facet, "FacetNull")
  expect_s3_class(season_plot$facet, "FacetNull")
})

test_that("the comparison's time-series plot shades the past forecast weeks", {
  raw_data <- tibble(date = seq.Date(as.Date("2024-01-06"), by = "1 week", length.out = 60),
                     target_group = "Overall", value = seq_len(60))
  window <- as.Date(c("2024-10-05", "2024-12-28"))
  plot_obj <- plot_uploaded_time_series(raw_data, forecast_date = max(raw_data$date), data_to_drop = "2 week",
                                        target_group = "Overall", evaluation_window = window)
  built <- ggplot_build(plot_obj)
  layers <- vapply(plot_obj$layers, function(l) class(l$geom)[1], character(1))
  rect <- built$data[[which(layers == "GeomRect")]]
  expect_equal(as.Date(rect$xmin, origin = "1970-01-01"), window[[1]] - 3.5)
  expect_equal(as.Date(rect$xmax, origin = "1970-01-01"), window[[2]] + 3.5)
  # the window is in the second half of the data, so its label ends at its right edge
  label <- built$data[[which(layers == "GeomText")]]
  expect_equal(label$hjust, 1)
  # no forecast-date line, and the excluded weeks are still marked
  expect_false("GeomVline" %in% layers)
  expect_true("Dropped from fit" %in% plot_obj$data$point_status)
  # without a window, the forecast-date line is drawn as before
  plain <- plot_uploaded_time_series(raw_data, max(raw_data$date), "0 weeks", "Overall")
  expect_true("GeomVline" %in% vapply(plain$layers, function(l) class(l$geom)[1], character(1)))
})

test_that("write_model_plots_pdf writes available plots to a PDF", {
  pdf_path <- withr::local_tempfile(fileext = ".pdf")
  plot_specs <- list(
    list(
      name = "Plot 1",
      plot = ggplot(tibble(x = 1:3, y = 1:3), aes(x, y)) + geom_line()
    ),
    list(
      name = "Plot 2",
      plot = ggplot(tibble(x = 1:3, y = c(3, 2, 1)), aes(x, y)) + geom_point()
    )
  )

  write_model_plots_pdf(plot_specs, pdf_path)

  expect_true(file.exists(pdf_path))
  expect_gt(file.info(pdf_path)$size, 0)
})

test_that("write_model_plots_pdf requires at least one plot", {
  expect_error(
    write_model_plots_pdf(list(), withr::local_tempfile(fileext = ".pdf")),
    "No model plots are available"
  )
})

test_that("the target-group picker offers All groups only for a few groups", {
  few <- paste("Group", 1:6)
  many <- paste("Group", 1:7)
  expect_equal(unname(target_group_choices(few)[[1]]), ALL_GROUPS_CHOICE)
  expect_false(ALL_GROUPS_CHOICE %in% target_group_choices(many))
  expect_false(ALL_GROUPS_CHOICE %in% target_group_choices("Overall"))
  expect_equal(resolve_target_group_choice(ALL_GROUPS_CHOICE, few), few)
  expect_equal(resolve_target_group_choice("Group 3", few), "Group 3")
  expect_equal(resolve_target_group_choice(NULL, few), few)
  # Too many to draw together: one group, even if "All groups" was asked for.
  expect_equal(resolve_target_group_choice(NULL, many), "Group 1")
  expect_equal(resolve_target_group_choice(ALL_GROUPS_CHOICE, many), "Group 1")
  expect_equal(resolve_target_group_choice("Gone", many), "Group 1")
  expect_equal(lengths(chunk_target_groups(paste("G", 1:14))), c(6L, 6L, 2L))
  expect_gt(forecast_plot_height(6), forecast_plot_height(1))
})

comparison_scores_fixture <- function(n_groups) {
  tidyr::expand_grid(model = c("Regular Baseline", "Model A", "Model B"),
                     target_group = sprintf("Region %02d", seq_len(n_groups))) |>
    mutate(mean_wis = 1, mean_relative_wis = runif(dplyr::n(), .5, 1.5))
}

test_that("the accuracy heatmap turns sideways and grows with many target groups", {
  narrow <- plot_retrospective_target_group_scores(comparison_scores_fixture(4))
  wide <- plot_retrospective_target_group_scores(comparison_scores_fixture(20))
  expect_equal(rlang::as_label(narrow$mapping$x), "target_group")
  expect_equal(rlang::as_label(wide$mapping$y), "target_group")
  expect_gt(retrospective_target_group_plot_height(20, 2), retrospective_target_group_plot_height(4, 2))
})

test_that("the comparison plots PDF has score pages and pages of six groups per model", {
  groups <- sprintf("Region %02d", 1:8)
  dates <- as.Date("2025-11-01") + 7 * 0:3
  forecasts <- tidyr::expand_grid(model = c("Model A", "Ensemble"), reference_date = dates, target_group = groups,
                                  output_type_id = c("0.025", "0.25", "0.5", "0.75", "0.975")) |>
    mutate(target_end_date = reference_date + 7, horizon = 1L, output_type = "quantile", value = 10)
  actual <- tidyr::expand_grid(date = dates + 7, target_group = groups) |> mutate(value = 10)
  by_date <- tidyr::expand_grid(model = c("Regular Baseline", "Model A"), reference_date = dates) |>
    mutate(mean_wis = 1, mean_relative_wis = 1)
  pages <- comparison_plot_pages(forecasts, actual, comparison_scores_fixture(8), by_date, dataset = "Flu")
  # 2 score pages + 2 models x 2 pages (6 + 2 groups); the combined forecast first.
  expect_length(pages, 6)
  expect_equal(pages[[1]]$labels$title, "Flu: Accuracy by target group")
  expect_equal(pages[[3]]$labels$title, "Flu: Combined forecast (Ensemble): past forecasts (page 1 of 2)")
  pdf_path <- withr::local_tempfile(fileext = ".pdf")
  write_model_plots_pdf(lapply(pages, function(p) list(plot = p)), pdf_path, width = 11, height = 8.5)
  expect_gt(file.info(pdf_path)$size, 0)
})
