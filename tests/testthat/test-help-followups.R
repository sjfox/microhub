# Interface changes made after writing the Help tab (December 2026): using a
# comparison's best versions in Real-time forecast and the date-order note.

test_that("the best versions are ticked, put first and other versions unticked", {
  configs <- default_model_configs()
  k5 <- new_model_config("starima", list(fourier_k = "5"), forecast = FALSE)
  configs <- add_model_configs(configs, k5)$configs
  expect_true(which(configs$id == k5$id) > which(configs$model_id == "starima")[[1]])

  best <- dplyr::bind_rows(new_model_config("starima", list(fourier_k = "5"), label = "From file"),
                           new_model_config("calcopycat"))
  result <- use_best_model_configs(configs, best)
  out <- result$configs
  starima <- out[out$model_id == "starima", ]
  expect_equal(starima$id[[1]], k5$id)
  expect_equal(starima$label[[1]], k5$label)  # keeps the name it already had
  expect_equal(starima$forecast, c(TRUE, FALSE))
  expect_true(out$forecast[out$model_id == "calcopycat"])
  expect_equal(nrow(out), nrow(configs))
  expect_equal(result$used, c(k5$label, out$label[out$model_id == "calcopycat"]))

  # The automatic combined forecast now takes the best STArima.
  members <- default_ensemble_members(out$label[out$forecast], out)
  expect_true(k5$label %in% members)

  # A version not yet in the list is added first among its model's versions.
  k2 <- new_model_config("starima", list(fourier_k = "2"))
  out2 <- use_best_model_configs(out, k2)$configs
  expect_equal(out2$id[out2$model_id == "starima"][[1]], k2$id)
  expect_equal(nrow(out2), nrow(out) + 1)
})

test_that("dates written with a day and month say how they were read", {
  expect_match(date_order_note(c("04/10/2025", "18/10/2025")), "day/month/year: 04/10/2025 is 4 October 2025")
  expect_match(date_order_note(c("10/04/2025", "10/11/2025")), "month/day/year: 10/04/2025 is 4 October 2025")
  expect_null(date_order_note(c("2025-10-04", "2025-10-11")))
})
