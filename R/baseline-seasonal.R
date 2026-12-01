# Fit and process opt baseline =================================================

fit_process_baseline_seasonal <- function(
  clean_data,
  fcast_horizon,
  quantiles_needed,
  seasonality,
  n_sim = 10000,
  data_type = "count",
  seed = 1L,
  # FALSE (default): a pure "typical year" forecast from the seasonal curve.
  # TRUE: "Follow the current level" -- shift the curve to recent data.
  anchor = FALSE,
  # TRUE: "Recalibrate uncertainty" -- with anchor = TRUE, ranges come from
  # how much the gap to the curve has changed over each horizon in the past
  # (narrower, widening with horizon). Has no effect without anchor.
  recalibrate = FALSE
) {
  df <- clean_data
  # Reproducible draws without disturbing the caller's random state.
  if (!is.null(seed)) {
    old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
    on.exit({
      if (is.null(old_seed)) {
        if (exists(".Random.seed", envir = globalenv())) rm(".Random.seed", envir = globalenv())
      } else {
        assign(".Random.seed", old_seed, envir = globalenv())
      }
    }, add = TRUE)
    set.seed(seed)
  }
  is_proportion <- identical(data_type, "proportion")

  weeks_in_mmwr_year <- function(y) {
    MMWRweek::MMWRweek(as.Date(sprintf("%d-12-28", y)))[["MMWRweek"]]
  }

  # App-wide season definition (season_week_of() in R/data_utils.R): seasons
  # start at MMWR week 31 in zones A-C and week 5 in zones D-E. The cyclic
  # smooth below makes the fit nearly independent of where the season starts.
  get_season_week <- function(x, seasonality) {
    season_week_of(x, seasonality)
  }

  fit_one_group <- function(df_group) {
    history_weeks <- get_season_week(df_group$date, seasonality)

    # gam_y (log(count + 1)) is only used on the count path below; it's cheap
    # to compute either way and keeps this block branch-free.
    train_df <- df_group |>
      mutate(
        count = value + 1,
        gam_y = log(count),
        season_week = history_weeks
      )

    if (nrow(train_df) < 10 || dplyr::n_distinct(train_df$season_week) < 5) {
      stop("needs at least 10 weeks of data covering 5 or more different weeks of the season",
           call. = FALSE)
    }

    k_basis <- min(20, dplyr::n_distinct(train_df$season_week) - 1)

    s <- mgcv::s
    # Cyclic smooths join the cycle at the knot ends. Without explicit knots
    # mgcv uses the min/max observed week, which forces week 1 to equal the
    # LAST week (a 51-week cycle). Place the ends half a week outside the
    # season so the last week flows into week 1 of the next season.
    cycle_len <- max(52L, max(train_df$season_week, na.rm = TRUE))
    cc_knots <- list(season_week = c(0.5, cycle_len + 0.5))
    model <- if (is_proportion) {
      # Native beta-regression GAM: fit the raw proportion directly as a
      # Beta-distributed response with a logit link on its mean, instead of
      # manually logit-transforming it and fitting a Gaussian residual model
      # around that transform. The fitted variance, mu*(1-mu)/(1+phi), is a
      # proper part of the Beta likelihood -- it naturally shrinks near 0/1
      # the way a constant-variance logit-normal residual would not -- and
      # mgcv clips any exact 0/1 observations to the open interval
      # internally (see ?mgcv::betar), so no manual epsilon-clip is needed.
      mgcv::gam(
        value ~ s(season_week, bs = "cc", k = k_basis),
        data = train_df,
        knots = cc_knots,
        family = mgcv::betar(link = "logit"),
        method = "REML"
      )
    } else {
      mgcv::gam(
        gam_y ~ s(season_week, bs = "cc", k = k_basis),
        data = train_df,
        knots = cc_knots,
        method = "REML"
      )
    }

    last_date <- max(train_df$date)
    last_week <- train_df |>
      arrange(date) |>
      dplyr::slice_tail(n = 1) |>
      dplyr::pull(season_week)

    season_cycle <- season_length_weeks(season_start_year(last_date, seasonality), seasonality)

    future_weeks <- ((last_week + seq_len(fcast_horizon) - 1) %% season_cycle) + 1
    newdata <- tibble(season_week = future_weeks)

    sim <- if (is_proportion) {
      # The Beta family's own dispersion IS the residual model here, so
      # there's no separate noise step layered on top: draw directly from
      # Beta(mu*phi, (1-mu)*phi) at each future week, using mgcv's fitted
      # precision parameter phi (variance = mu*(1-mu)/(1+phi)). This is the
      # same mean-precision Beta parameterization used for Copycat's and
      # INLA's beta noise elsewhere in the app.
      mu <- as.numeric(predict(model, newdata = newdata, type = "response"))
      phi <- model$family$getTheta(TRUE)
      mu_rep <- rep(mu, each = n_sim)
      matrix(
        rbeta(n_sim * length(mu), shape1 = mu_rep * phi, shape2 = (1 - mu_rep) * phi),
        nrow = n_sim,
        ncol = length(mu)
      )
    } else {
      eta <- as.numeric(predict(model, newdata = newdata))
      sigma <- rep(sqrt(model$sig2), length(eta))
      if (isTRUE(anchor)) {
        # Anchor the seasonal shape to the current level: shift the curve by
        # how far the last 3 weeks sat above/below it. Pure climatology can be
        # several times off when reporting or population coverage changed
        # (e.g. a surveillance system that now reports 10x fewer cases).
        resid <- train_df$gam_y[order(train_df$date)] - as.numeric(stats::fitted(model))[order(train_df$date)]
        offset <- mean(utils::tail(resid, 3))
        eta <- eta + offset
        if (isTRUE(recalibrate)) {
          # Recalibrated uncertainty: the anchored forecast's error h weeks
          # ahead is how much the gap to the curve changes over h weeks, so
          # use the spread of those changes in the historical data. Without
          # this the fixed whole-history spread above is kept.
          sigma <- vapply(seq_along(eta), function(h) {
            if (length(resid) <= h + 3) return(sqrt(model$sig2))
            stats::sd(utils::tail(resid, -h) - utils::head(resid, -h), na.rm = TRUE)
          }, numeric(1))
        }
      }
      sim_raw <- matrix(
        rnorm(n_sim * length(eta), mean = rep(eta, each = n_sim), sd = rep(sigma, each = n_sim)),
        nrow = n_sim,
        ncol = length(eta)
      )
      sim_raw |>
        exp() |>
        {\(x) pmax(x - 1, 0)}()
    }

    qs <- purrr::map_dfr(seq_len(ncol(sim)), function(h) {
      tibble(
        horizon = h,
        output_type_id = as.character(quantiles_needed),
        value = as.numeric(quantile(sim[, h], probs = quantiles_needed, na.rm = TRUE))
      )
    })

    qs |>
      mutate(
        target_group = df_group$target_group[1],
        output_type = "quantile"
      ) |>
      select(horizon, target_group, output_type, output_type_id, value)
  }

  # One group that can't be fit (too short, or an all-zero series) shouldn't
  # stop the forecast for every other group; it is left out and reported.
  df <- df |> mutate(date = as.Date(date))
  results <- tryCatch(
    fit_groups_safely(sort(unique(as.character(df$target_group))), function(grp) {
      fit_one_group(df |> filter(target_group == grp))
    }),
    error = function(e) {
      stop("The Seasonal Baseline could not be fit for any group: ", conditionMessage(e),
           call. = FALSE)
    }
  )

  skipped <- skipped_groups(results)
  out <- results |>
    mutate(output_type_id = as.character(output_type_id)) |>
    dplyr::select(
      horizon,
      target_group,
      output_type,
      output_type_id,
      value
    )
  if (length(skipped) > 0) attr(out, "skipped_groups") <- skipped
  out
}
