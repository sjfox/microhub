# Regression tests for the issues found in the pre-release review of the
# phase-2 workflow (December 2026).

source(test_path("../../R/validate_neighbor_graph.R"))

write_weekly_csv <- function(lines, encoding = "UTF-8") {
  path <- tempfile(fileext = ".csv")
  text <- paste(lines, collapse = "\n")
  if (!identical(encoding, "UTF-8")) text <- iconv(text, from = "UTF-8", to = encoding)
  con <- file(path, open = "wb")
  writeBin(charToRaw(text), con)
  close(con)
  path
}

weekly_lines <- function(datasets, n = 60, value = function(i) i) {
  dates <- seq(as.Date("2024-01-06"), by = "week", length.out = n)
  rows <- unlist(lapply(datasets, function(d) {
    vapply(seq_len(n), function(i) paste0(d, ",", format(dates[i]), ",Overall,", value(i)), character(1))
  }))
  c("dataset,date,target_group,value", rows)
}

# Stored forecasts follow the configuration list --------------------------------

forecast_for <- function(label) {
  df <- tibble::tibble(model = label, value = 1)
  attr(df, "microhub_config") <- tibble::tibble(id = "x", label = label)
  df
}

test_that("removing a configuration drops only its own forecast", {
  configs <- default_model_configs()
  ids <- configs$id[1:3]
  results <- setNames(lapply(configs$label[1:3], forecast_for), ids)
  fixed <- reconcile_model_results(results, configs[-2, ], members = configs$label[c(1, 3)])
  expect_identical(names(fixed$results), ids[c(1, 3)])
  expect_identical(fixed$dropped, configs$label[2])
  expect_true(fixed$members_valid)
})

test_that("removing a member of the combined forecast flags it", {
  configs <- default_model_configs()
  results <- setNames(lapply(configs$label[1:2], forecast_for), configs$id[1:2])
  fixed <- reconcile_model_results(results, configs[-2, ], members = configs$label[1:2])
  expect_false(fixed$members_valid)
})

test_that("a renamed configuration's forecast and membership take the new name", {
  configs <- default_model_configs()
  results <- setNames(lapply(configs$label[1:2], forecast_for), configs$id[1:2])
  old <- configs$label[2]
  configs$label[2] <- "My renamed one"
  fixed <- reconcile_model_results(results, configs, members = c(configs$label[1], old))
  expect_identical(unique(fixed$results[[2]]$model), "My renamed one")
  expect_identical(attr(fixed$results[[2]], "microhub_config")$label, "My renamed one")
  expect_identical(fixed$members, c(configs$label[1], "My renamed one"))
  expect_length(fixed$dropped, 0)
})

# Explore models ---------------------------------------------------------------

test_that("whole-number settings refuse decimals instead of truncating them", {
  int_param <- names(Filter(function(sp) identical(sp$type, "numeric") && identical(sp$default, as.integer(sp$default)),
                            model_catalog()$calcopycat$params))[1]
  skip_if(is.na(int_param))
  params <- setNames(list(model_catalog()$calcopycat$params[[int_param]]$default + 0.7), int_param)
  expect_error(model_config_params("calcopycat", params), "whole number")
})

test_that("a generated variant name that an outside model uses is numbered", {
  configs <- default_model_configs()
  configs <- configs[configs$model_id != "calcopycat", , drop = FALSE]
  auto <- model_config_auto_label("calcopycat", model_param_defaults("calcopycat"))
  out <- explore_variant_config(configs, "calcopycat", model_param_defaults("calcopycat"), reserved = auto)
  expect_true(out$added)
  expect_false(tolower(out$config$label) == tolower(auto))
  # A name the user typed that clashes is still refused.
  expect_error(explore_variant_config(configs, "calcopycat", model_param_defaults("calcopycat"),
                                      label = "Theirs", reserved = "Theirs"), "outside model")
})

# Uploads ----------------------------------------------------------------------

test_that("a Windows-1252 file with accented dataset names is read, not a crash", {
  path <- write_weekly_csv(weekly_lines(c("São Paulo", "Perú")), encoding = "windows-1252")
  check <- check_weekly_upload(path)
  expect_true(check$ok)
  expect_setequal(dataset_values(check$data), c("São Paulo", "Perú"))
  expect_true(all(validUTF8(dataset_values(check$data))))
})

test_that("numbers with thousands separators or decimal commas are refused", {
  lines <- c("date,target_group,value",
             vapply(seq_len(60), function(i) paste0(format(as.Date("2024-01-06") + 7 * (i - 1)), ",Overall,",
                                                   if (i == 10) "\"1,234\"" else i), character(1)))
  check <- check_weekly_upload(write_weekly_csv(lines))
  expect_false(check$ok)
  expect_match(paste(check$errors, collapse = " "), "thousands separators")
})

test_that("an unexpected reading error is reported, not thrown", {
  path <- tempfile(fileext = ".csv")
  writeBin(as.raw(c(0xff, 0xfe, 0x00, 0x41)), path)
  expect_no_error(check <- check_weekly_upload(path))
  expect_false(check$ok)
})

# INFLAenza neighbor graph ------------------------------------------------------

test_that("the neighbor-graph check counts Overall for proportion data", {
  data <- tibble::tibble(dataset = "A", date = as.Date("2024-01-06"), target_group = c("Overall", "Kids"), value = 0.1)
  edges <- tibble::tibble(target_group = "Kids", neighbor = "Adults")
  expect_identical(datasets_without_neighbor_graph(edges, data), character())
  expect_identical(datasets_without_neighbor_graph(edges, data, data_types = list(A = "proportion")), "A")
})

# Comparisons ------------------------------------------------------------------

test_that("a combined forecast on proportion data keeps its decimals", {
  fc <- tidyr::expand_grid(model = c("M1", "M2"), reference_date = as.Date("2025-01-04"), target_group = "Overall",
                           horizon = 1, target_end_date = as.Date("2025-01-11"), output_type = "quantile",
                           output_type_id = c("0.025", "0.5", "0.975"))
  fc$value <- ifelse(fc$output_type_id == "0.5", 0.02, ifelse(fc$output_type_id == "0.025", 0.015, 0.03))
  ens <- build_retrospective_ensemble(fc, ensemble_members = c("M1", "M2"), data_type = "proportion")
  skip_if(is.null(ens))
  expect_true(all(ens$value > 0 & ens$value < 1))
})
