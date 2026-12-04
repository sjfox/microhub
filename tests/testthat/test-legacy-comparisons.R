# Opening comparisons saved by MicroHub 2.1, before shared model
# configurations. fixtures/comparison-v2.1 was written by the 2.1 code: one
# forecast week, Delaware and Maryland (no population column), and runs named
# after all their settings, including a non-default flexGBQR (over 80
# characters), INFLAenza's old default (use_offset=false), Copycat (a name
# with ";" in it) and a STArima variant with a chosen name.

legacy_dir <- function() test_path("fixtures", "comparison-v2.1")

test_that("saved ensemble members are split correctly even when names contain ';'", {
  expect_identical(retrospective_split_member_labels("A;B", c("A", "B")), c("A", "B"))
  known <- c("Copycat (a=1; b=2)", "STArima (fourier_k=3)", "B")
  expect_identical(retrospective_split_member_labels("STArima (fourier_k=3);Copycat (a=1; b=2);B", known),
                   c("STArima (fourier_k=3)", "Copycat (a=1; b=2)", "B"))
  expect_identical(retrospective_split_member_labels(NA_character_, known), character())
  loaded <- load_retrospective_run(legacy_dir())
  expect_length(loaded$result$ensemble_models, 5)
  expect_true(all(loaded$result$ensemble_models %in% loaded$result$run_configs$run_label))
})

test_that("a 2.1 comparison merges into the shared list without errors or duplicates", {
  loaded <- load_retrospective_run(legacy_dir())
  rc <- loaded$result$run_configs
  merged <- NULL
  expect_no_error(merged <- merge_comparison_configs(default_model_configs(), rc, has_population = FALSE))
  # INFLAenza's old default (use_offset=false) is today's default on data without a population column
  expect_equal(sum(merged$model_id == "inla"), 1)
  expect_equal(sum(merged$model_id == "calcopycat"), 1)
  expect_identical(merged$label, c("Regular Baseline", "Seasonal Baseline", "Optimal Baseline", "INFLAenza", "Copycat",
                                   "flexGBQR", "flexGBQR (Bags: 10 \u00b7 Rounds: 20)", "STArima", "STArima K1 (custom name)"))
  expect_true(all(nchar(merged$label) <= MODEL_CONFIG_LABEL_MAX))
  expect_equal(sum(merged$compare), nrow(rc))
  # with a population column the old INFLAenza setting is a real difference
  with_pop <- merge_comparison_configs(default_model_configs(), rc, has_population = TRUE)
  expect_equal(sum(with_pop$model_id == "inla"), 2)
})

test_that("a 2.1 comparison's generated names are replaced everywhere, chosen names kept", {
  loaded <- load_retrospective_run(legacy_dir())
  rc <- loaded$result$run_configs
  merged <- merge_comparison_configs(default_model_configs(), rc, has_population = FALSE)
  map <- legacy_label_map(rc, merged, has_population = FALSE)
  expect_setequal(names(map), setdiff(rc$run_label, "STArima K1 (custom name)"))
  expect_identical(unname(map[["Regular Baseline (default)"]]), "Regular Baseline")
  expect_identical(unname(map[["STArima (fourier_k=3)"]]), "STArima")
  expect_identical(unname(map[[grep("^INFLAenza", names(map), value = TRUE)]]), "INFLAenza")
  result <- relabel_retrospective_result(loaded$result, map)
  new_names <- c(unname(map), "STArima K1 (custom name)")
  expect_setequal(setdiff(unique(result$forecasts$model), "Ensemble"), new_names)
  for (tbl in result$scores) if (is.data.frame(tbl) && "model" %in% names(tbl) && nrow(tbl) > 0) {
    expect_true(all(setdiff(unique(tbl$model), "Ensemble") %in% new_names))
  }
  expect_setequal(result$run_configs$run_label, new_names)
  expect_true(all(result$ensemble_models %in% new_names))
  expect_true(all(unname(result$scoring_reference) == "Regular Baseline"))
  # scores still refer to the reference by its new name
  overall <- result$scores$overall
  expect_equal(overall$mean_relative_wis[overall$model == "Regular Baseline"], 1)
})

test_that("extending a 2.1 comparison reuses its stored runs", {
  loaded <- load_retrospective_run(legacy_dir())
  rc <- loaded$result$run_configs
  merged <- merge_comparison_configs(default_model_configs(), rc, has_population = FALSE)
  current <- model_configs_as_run_configs(merged[merged$compare, , drop = FALSE])
  aligned <- align_run_ids_with_result(current, rc, has_population = FALSE)
  expect_true(all(rc$run_id %in% aligned$run_id))
})
