# STArima model ===============================================================

starima_require_fable <- function() {
  required <- c("tsibble", "fable", "fabletools", "feasts")
  missing <- required[
    !vapply(required, requireNamespace, logical(1), quietly = TRUE)
  ]

  if (length(missing) > 0) {
    stop(
      "STArima requires these packages: ",
      paste(missing, collapse = ", "),
      ". Install them with R/install-packages.R.",
      call. = FALSE
    )
  }

  suppressPackageStartupMessages({
    library(tsibble)
    library(fable)
    library(fabletools)
    library(feasts)
  })

  invisible(TRUE)
}

starima_as_tsibble <- function(data) {
  # fable's STL and ARIMA refuse series with missing weeks (they return a NULL
  # model, which later surfaces as a confusing "object 'lambda' not found" or
  # "invalid first argument" error). Fill missing weeks by linear
  # interpolation within each group so a few missed reports don't stop the
  # model; dates outside a group's observed range are not added.
  data |>
    dplyr::mutate(date = as.Date(date), value = as.numeric(value)) |>
    dplyr::arrange(target_group, date) |>
    dplyr::group_by(target_group) |>
    dplyr::group_modify(function(g, key) {
      all_dates <- seq(min(g$date), max(g$date), by = "week")
      if (length(all_dates) == nrow(g) && all(g$date == all_dates)) return(g)
      ok <- !is.na(g$value)
      tibble::tibble(
        date = all_dates,
        value = stats::approx(as.numeric(g$date[ok]), g$value[ok], xout = as.numeric(all_dates), rule = 2)$y
      )
    }) |>
    dplyr::ungroup() |>
    tsibble::as_tsibble(
      index = date,
      key = target_group
    )
}

# Used when Guerrero's method cannot estimate a group's lambda.
STARIMA_FALLBACK_LAMBDA <- 0.5

starima_compute_lambdas <- function(train_tsibble, lambda_data = NULL) {
  lambda_tsibble <- if (is.null(lambda_data) || nrow(lambda_data) == 0) {
    train_tsibble
  } else {
    starima_as_tsibble(lambda_data)
  }

  # Lambda is chosen for each group on its own. Computed for all groups in one
  # features() call, a single group that errors stopped STArima for every
  # group on that date (seen in the validation suite on US RSV as "In index:
  # N ... object 'lambda' not found", only in long-running R sessions). A
  # group whose lambda cannot be estimated gets a square-root transform.
  groups <- unique(lambda_tsibble$target_group)
  lambda_table <- tibble::tibble(
    target_group = groups,
    lambda_guerrero = vapply(groups, function(grp) {
      tryCatch({
        out <- lambda_tsibble |>
          dplyr::filter(target_group == grp) |>
          fabletools::features(value, features = feasts::guerrero)
        val <- out$lambda_guerrero[[1]]
        if (is.finite(val)) val else STARIMA_FALLBACK_LAMBDA
      }, error = function(e) STARIMA_FALLBACK_LAMBDA)
    }, numeric(1), USE.NAMES = FALSE)
  )

  # Guerrero's method often picks lambda ~ 0 (a log scale) for series that
  # start near zero, such as early-season RSV. On that scale the ARIMA trend
  # and its uncertainty grow exponentially once back-transformed, giving
  # upper ranges of millions after a jump from single digits. A floor keeps
  # the transform closer to a square root, which the validation suite showed
  # is far more stable (see validation/README.md).
  min_lambda <- getOption("microhub.starima_min_lambda", 0.25)
  lambdas <- pmin(pmax(lambda_table$lambda_guerrero, min_lambda), 1)
  stats::setNames(lambdas, lambda_table$target_group)
}

# The seasonal model needs more than two full years, so that each Fourier
# term is estimated from at least two seasons; shorter series use a plain
# ARIMA.
STARIMA_MIN_SEASONAL_WEEKS <- 2L * 52L + 1L

# Number of Fourier sine/cosine pairs (K) describing the yearly shape: K = 1
# is one smooth wave a year; larger K allows sharper or lopsided seasons.
# "auto" picks K from STARIMA_FOURIER_K_CHOICES for each group by AICc.
STARIMA_DEFAULT_FOURIER_K <- 3L
STARIMA_FOURIER_K_CHOICES <- 1:6

starima_fourier_k <- function(fourier_k = STARIMA_DEFAULT_FOURIER_K) {
  if (is.null(fourier_k) || length(fourier_k) != 1 || is.na(fourier_k)) {
    return(STARIMA_DEFAULT_FOURIER_K)
  }
  if (identical(tolower(as.character(fourier_k)), "auto")) return("auto")
  k <- suppressWarnings(as.integer(fourier_k))
  if (is.na(k) || !k %in% STARIMA_FOURIER_K_CHOICES) {
    stop("STArima's Fourier terms (K) must be ", min(STARIMA_FOURIER_K_CHOICES), "-",
         max(STARIMA_FOURIER_K_CHOICES), " or \"auto\".", call. = FALSE)
  }
  k
}

starima_generate <- function(fit, h, n_sims) {
  fit |>
    fabletools::generate(h = h, times = n_sims, bootstrap = TRUE) |>
    tibble::as_tibble()
}

# The models tried for each group, in order. `seasonal` is a regression on K
# Fourier sine/cosine pairs with ARIMA errors (no seasonal ARIMA terms): one
# model in which the yearly shape is a fixed, smooth curve and the ARIMA
# errors follow the current trend. In the validation suite (Dec 2026, training
# from March 2022) K = 3 had geometric-mean relative WIS 0.79 against 0.89 for
# the previous STL-based STArima, with 3 of 21 datasets worse than the
# baseline (8 before) and 95% coverage 0.92 (0.86 before).
starima_specs <- function(lambda, fourier_k, use_seasonal, is_proportion) {
  specs <- if (isTRUE(is_proportion)) {
    list(
      seasonal = if (use_seasonal) {
        if (identical(fourier_k, "auto")) "auto"
        else ARIMA(value ~ fourier(period = 52, K = fourier_k) + PDQ(0, 0, 0))
      },
      arima = ARIMA(value),
      rw = RW(value)
    )
  } else {
    list(
      seasonal = if (use_seasonal) {
        if (identical(fourier_k, "auto")) "auto"
        else ARIMA(box_cox(value, lambda) ~ fourier(period = 52, K = fourier_k) + PDQ(0, 0, 0))
      },
      arima = ARIMA(box_cox(value, lambda)),
      rw = RW(box_cox(value, lambda))
    )
  }
  Filter(Negate(is.null), specs)
}

# K chosen by AICc. AICc only compares models with the same differencing, so
# the differencing is first chosen with K = 2 and then held fixed for every K.
starima_fit_fourier_auto <- function(group_train, lambda, is_proportion,
                                     Ks = STARIMA_FOURIER_K_CHOICES) {
  fit_k <- function(k, d = NULL) {
    spec <- if (isTRUE(is_proportion)) {
      if (is.null(d)) ARIMA(value ~ fourier(period = 52, K = k) + PDQ(0, 0, 0))
      else ARIMA(value ~ fourier(period = 52, K = k) + pdq(d = d) + PDQ(0, 0, 0))
    } else {
      if (is.null(d)) ARIMA(box_cox(value, lambda) ~ fourier(period = 52, K = k) + PDQ(0, 0, 0))
      else ARIMA(box_cox(value, lambda) ~ fourier(period = 52, K = k) + pdq(d = d) + PDQ(0, 0, 0))
    }
    suppressWarnings(fabletools::model(group_train, m = spec))
  }
  base <- fit_k(2L)
  if (inherits(base$m[[1]]$fit, "null_mdl")) stop("the K = 2 model could not be fit")
  d <- base$m[[1]]$fit$spec$d[[1]]
  fits <- lapply(Ks, fit_k, d = d)
  aicc <- vapply(fits, function(f) {
    if (inherits(f$m[[1]]$fit, "null_mdl")) return(Inf)
    a <- fabletools::glance(f)$AICc
    if (length(a) == 1 && is.finite(a)) a else Inf
  }, numeric(1))
  if (!any(is.finite(aicc))) stop("no Fourier model could be fit")
  best <- which.min(aicc)
  attr(fits[[best]], "fourier_k") <- Ks[[best]]
  fits[[best]]
}

starima_simulate_one_group <- function(group_train,
                                       lambda,
                                       h,
                                       n_sims,
                                       fourier_k = STARIMA_DEFAULT_FOURIER_K,
                                       is_proportion = FALSE) {
  fourier_k <- starima_fourier_k(fourier_k)
  group_sd <- stats::sd(group_train$value, na.rm = TRUE)
  if (!is.finite(group_sd) || group_sd == 0) {
    return(tibble::tibble(
      target_group = group_train$target_group[[1]],
      date = rep(max(group_train$date) + seq_len(h) * 7L, each = n_sims),
      .sim = rep(group_train$value[[1]], h * n_sims)
    ))
  }

  # `group_train$value` has already been put on the logit scale upstream (in
  # fit_process_starima()) when is_proportion is TRUE, so the specs fit
  # directly on it -- Box-Cox is skipped entirely rather than layered on top,
  # since Box-Cox has no notion of an upper bound and a proportion series
  # hovering near 1 could otherwise still be simulated above it.
  #
  # Specs are tried in order until one fits and simulates: the Fourier
  # seasonal model (with enough history), then a plain ARIMA, then a random
  # walk. Short, gappy or near-zero series (new reporters, early RSV) often
  # break the first two; the random walk keeps them in the forecast.
  use_seasonal <- nrow(group_train) >= STARIMA_MIN_SEASONAL_WEEKS
  specs <- starima_specs(lambda, fourier_k, use_seasonal, is_proportion)

  problems <- character()
  for (nm in names(specs)) {
    sims <- tryCatch({
      group_fit <- if (identical(specs[[nm]], "auto")) {
        starima_fit_fourier_auto(group_train, lambda, is_proportion)
      } else {
        suppressWarnings(fabletools::model(group_train, m = specs[[nm]]))
      }
      if (inherits(group_fit$m[[1]]$fit, "null_mdl")) stop("the model could not be fit")
      out <- starima_generate(group_fit, h, n_sims)
      if (!any(is.finite(out$.sim))) stop("the simulations were all missing")
      attr(out, "starima_spec") <- nm
      attr(out, "fourier_k") <- if (nm == "seasonal") {
        if (identical(fourier_k, "auto")) attr(group_fit, "fourier_k") else fourier_k
      }
      out
    }, error = function(e) {
      problems[[nm]] <<- conditionMessage(e)
      NULL
    })
    if (!is.null(sims)) return(sims)
  }

  stop("STArima could not fit a model for ", group_train$target_group[[1]],
       " with ", nrow(group_train), " weeks of data (", problems[[length(problems)]], ").",
       call. = FALSE)
}

starima_quantiles_from_sims <- function(sims, quantiles_needed, last_train_date, is_proportion = FALSE) {
  sims <- tibble::as_tibble(sims)

  if (isTRUE(is_proportion)) {
    # Invert the logit transform applied upstream; plogis() is already
    # bounded to (0, 1).
    sims <- dplyr::mutate(sims, .sim = plogis(.sim))
  }

  sims |>
    dplyr::group_by(target_group, date) |>
    dplyr::reframe(
      output_type_id = round(quantiles_needed, 3),
      value = stats::quantile(.sim, probs = quantiles_needed, na.rm = TRUE)
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      horizon = as.integer(as.numeric(
        difftime(as.Date(date), as.Date(last_train_date), units = "days")
      ) / 7),
      output_type = "quantile",
      output_type_id = as.character(output_type_id),
      value = if (isTRUE(is_proportion)) pmin(pmax(value, 0), 1) else pmax(value, 0)
    ) |>
    dplyr::select(
      horizon,
      target_group,
      output_type,
      output_type_id,
      value
    )
}

fit_process_starima <- function(clean_data,
                                fcast_horizon,
                                quantiles_needed,
                                fourier_k = STARIMA_DEFAULT_FOURIER_K,
                                n_sim = 1000L,
                                base_seed = 12345L,
                                origin_date = NULL,
                                lambda_data = NULL,
                                data_type = "count") {
  starima_require_fable()
  fourier_k <- starima_fourier_k(fourier_k)

  is_proportion <- identical(data_type, "proportion")
  starima_logit_eps <- 1e-4

  clean_data <- clean_data |>
    dplyr::mutate(date = as.Date(date)) |>
    dplyr::filter(!is.na(date), !is.na(value)) |>
    dplyr::arrange(target_group, date)

  if (is_proportion) {
    clean_data <- clean_data |>
      dplyr::mutate(value = qlogis(pmin(pmax(value, starima_logit_eps), 1 - starima_logit_eps)))
  }

  seed_date <- if (!is.null(origin_date)) {
    as.Date(origin_date)
  } else {
    max(clean_data$date, na.rm = TRUE)
  }
  if (!is.null(base_seed) && !is.na(seed_date)) {
    set.seed(base_seed + as.integer(seed_date))
  }

  train_tsibble <- starima_as_tsibble(clean_data)
  # Box-Cox lambda estimation is irrelevant in proportion mode since Box-Cox
  # itself is bypassed in starima_simulate_one_group() below.
  lambdas <- if (is_proportion) NULL else starima_compute_lambdas(train_tsibble, lambda_data = lambda_data)
  last_train_date <- max(clean_data$date, na.rm = TRUE)

  # Each group is fit on its own; one that can't be fit even as a random walk
  # is left out (and reported) instead of stopping every other group.
  fit_groups_safely(unique(train_tsibble$target_group), function(grp) {
    group_train <- train_tsibble |>
      dplyr::filter(target_group == grp)

    sims <- starima_simulate_one_group(
      group_train = group_train,
      lambda = if (is_proportion) NA_real_ else lambdas[[grp]],
      h = fcast_horizon,
      n_sims = n_sim,
      fourier_k = fourier_k,
      is_proportion = is_proportion
    )

    if (any(is.na(sims$.sim))) {
      warning("STArima generated NA simulation values for ", grp, "; quantiles will ignore them.")
    }

    starima_quantiles_from_sims(
      sims = sims,
      quantiles_needed = quantiles_needed,
      last_train_date = last_train_date,
      is_proportion = is_proportion
    )
  })
}
