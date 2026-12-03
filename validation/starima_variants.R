# Alternative STArima structures, for the validation suite only =================
#
# Run with `Rscript validation/run_suite.R --starima-variants`. Each is scored
# like any other model but is not part of the ensemble. The app's STArima
# (R/STArima.R, Fourier K = 3 by default) runs as "STArima"; these compare it
# with:
#
#   starima_fourier_auto  the app's STArima with K chosen per group by AICc
#                         (its "auto" setting)
#   starima_stl_original  the STArima released in 2.1.0: STL with its default
#                         (slowly changing) seasonal window, then ARIMA on the
#                         seasonally adjusted series
#
# The original shares STArima's Box-Cox transform, bootstrapped simulation and
# fallbacks (plain ARIMA, then a random walk).

# fable's seasonal random-walk simulator (used for the STL seasonal component)
# warns "longer argument not a multiple of length of shorter" whenever the
# number of steps doesn't divide 52. The simulated values are correct, so
# only that warning is muffled.
starima_stl_generate <- function(fit, h, n_sims) {
  withCallingHandlers(
    starima_generate(fit, h, n_sims),
    warning = function(w) {
      msg <- paste(conditionMessage(w), if (!is.null(w$parent)) conditionMessage(w$parent))
      if (grepl("not a multiple of length", msg, fixed = TRUE)) invokeRestart("muffleWarning")
    }
  )
}

starima_stl_original_simulate <- function(group_train, lambda, h, n_sims) {
  group_sd <- stats::sd(group_train$value, na.rm = TRUE)
  if (!is.finite(group_sd) || group_sd == 0) {
    return(tibble::tibble(
      target_group = group_train$target_group[[1]],
      date = rep(max(group_train$date) + seq_len(h) * 7L, each = n_sims),
      .sim = rep(group_train$value[[1]], h * n_sims)
    ))
  }
  specs <- list(
    stl = if (nrow(group_train) >= STARIMA_MIN_SEASONAL_WEEKS)
      decomposition_model(STL(box_cox(value, lambda) ~ season(period = 52)), ARIMA(season_adjust)),
    arima = ARIMA(box_cox(value, lambda)),
    rw = RW(box_cox(value, lambda))
  ) |>
    Filter(f = Negate(is.null))
  problems <- character()
  for (nm in names(specs)) {
    sims <- tryCatch({
      fit <- suppressWarnings(fabletools::model(group_train, m = specs[[nm]]))
      if (inherits(fit$m[[1]]$fit, "null_mdl")) stop("the model could not be fit")
      out <- starima_stl_generate(fit, h, n_sims)
      if (!any(is.finite(out$.sim))) stop("the simulations were all missing")
      out
    }, error = function(e) {
      problems[[nm]] <<- conditionMessage(e)
      NULL
    })
    if (!is.null(sims)) return(sims)
  }
  stop("could not fit a model for ", group_train$target_group[[1]], " (",
       problems[[length(problems)]], ").", call. = FALSE)
}

fit_process_starima_stl_original <- function(clean_data, fcast_horizon, quantiles_needed,
                                             n_sim = 1000L, base_seed = 12345L) {
  starima_require_fable()
  clean_data <- clean_data |>
    dplyr::mutate(date = as.Date(date)) |>
    dplyr::filter(!is.na(date), !is.na(value)) |>
    dplyr::arrange(target_group, date)
  last_train_date <- max(clean_data$date, na.rm = TRUE)
  # Same seed rule as the app's STArima (origin = week after the last data).
  set.seed(base_seed + as.integer(last_train_date + 7L))
  train_tsibble <- starima_as_tsibble(clean_data)
  lambdas <- starima_compute_lambdas(train_tsibble)
  fit_groups_safely(unique(train_tsibble$target_group), function(grp) {
    group_train <- dplyr::filter(train_tsibble, target_group == grp)
    sims <- starima_stl_original_simulate(group_train, lambdas[[grp]], fcast_horizon, n_sim)
    starima_quantiles_from_sims(sims, quantiles_needed, last_train_date)
  })
}

starima_variant_runners <- function() {
  list(
    starima_fourier_auto = list(
      label = "STArima (Fourier auto K)",
      run = function(train_data, horizon, quantiles_needed, seasonality, params = list()) {
        fit_process_starima(train_data, horizon, quantiles_needed, fourier_k = "auto",
                            origin_date = max(as.Date(train_data$date), na.rm = TRUE) + 7L)
      }
    ),
    starima_stl_original = list(
      label = "STArima (original STL)",
      run = function(train_data, horizon, quantiles_needed, seasonality, params = list()) {
        fit_process_starima_stl_original(train_data, horizon, quantiles_needed)
      }
    )
  )
}
