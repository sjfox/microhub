# Shared model configurations =================================================
#
# A *model configuration* is one model plus its settings, under a name the
# user sees ("STArima", "STArima (K: 5)"). One table of configurations is
# shared by every part of the app: Generate forecast runs those ticked for
# Forecast, Test model performance runs those ticked for Compare, and the
# Research tabs run one at a time. Everything in this file is pure (no Shiny
# state) so it can be unit-tested; server/model_configs.R holds the UI.
#
# model_catalog() is the single source of truth for which models exist and
# which settings each one accepts. retrospective_parameter_specs()
# (R/retrospective.R) derives from it, and fit_model_config() below is the one
# place any configuration is fitted -- weekly forecasts and comparisons both
# call it, so the same settings always mean the same fit.

model_catalog <- function() {
  list(
    baseline_regular = list(
      label = "Regular Baseline", kind = "baseline",
      description = "Carries the latest level forward with widening uncertainty. The reference every comparison is scored against.",
      params = list()
    ),
    baseline_seasonal = list(
      label = "Seasonal Baseline", kind = "baseline",
      description = "Forecasts what a typical year looks like at this time of the season.",
      params = list(
        follow_current_level = list(
          label = "Follow the current level", short = "Follows level", type = "logical", default = FALSE,
          help = "Keeps the seasonal shape but moves it up or down to match the last 3 weeks of data. Turn on if reporting has grown or shrunk a lot compared with earlier years."
        ),
        recalibrate_uncertainty = list(
          label = "Recalibrate uncertainty (needs Follow the current level)", short = "Recalibrated", type = "logical", default = FALSE,
          help = "Makes the forecast range reflect how far the data have drifted from the seasonal curve in the past: narrower, and widening the further ahead you forecast.",
          advanced = TRUE
        )
      )
    ),
    baseline_opt = list(
      label = "Optimal Baseline", kind = "baseline",
      description = "Like the Regular Baseline but uses only the last 8 weeks to judge uncertainty.",
      params = list()
    ),
    inla = list(
      label = "INFLAenza", kind = "standard",
      description = "Bayesian model of trend and seasonality, sharing information across target groups.",
      params = list(
        forecast_uncertainty = list(
          label = "How quickly can trends change?", short = "Trend change", type = "choice", default = "default",
          choices = c("Flexible (default)" = "default", "Moderate" = "small", "Steady" = "tiny"),
          help = "Steadier settings give narrower forecast ranges but react more slowly to sudden changes."
        ),
        use_offset = list(
          label = "Use population column (when the data include one)", short = "Population", type = "logical", default = TRUE,
          help = "Models rates per person instead of raw counts. Ignored for proportion data or when there is no population column."
        ),
        seasonal = list(
          label = "Seasonality", short = "Seasonality", type = "choice", default = "shared",
          choices = c("Shared across all groups (default)" = "shared", "One curve per seasonal group" = "season_group",
                      "One curve per target group" = "target_group"),
          help = "Separate curves need enough seasons per group. One curve per seasonal group needs a seasonal groups file (Real-time forecast \u203a Explore models \u203a INFLAenza \u203a Advanced settings).",
          advanced = TRUE
        ),
        interaction = list(
          label = "Group structure", short = "Groups", type = "choice", default = "exchangeable",
          choices = c("Exchangeable (default)" = "exchangeable", "Independent (iid)" = "iid", "None (shared trend)" = "none",
                      "Exchangeable + main trend" = "exchangeable_main", "Independent + main trend" = "iid_main",
                      "Spatial (neighbor graph)" = "besagproper"),
          help = "How target groups' trends relate. Spatial (set in Real-time forecast \u203a Explore models \u203a INFLAenza) needs a neighbor graph, uploaded under its Advanced settings; without one it falls back to Exchangeable.",
          advanced = TRUE
        )
      )
    ),
    calcopycat = list(
      label = "Copycat", kind = "standard",
      description = "Finds past weeks whose recent trend looks like now, and copies what happened next.",
      params = list(
        recent_weeks_touse = list(
          label = "Weeks of recent trend to match", short = "Trend weeks", type = "numeric", default = 12L,
          min = 3L, max = 50L, step = 1L,
          help = "How many recent weeks are compared with past seasons. Fewer weeks react faster; more weeks are steadier."
        ),
        resp_week_range = list(
          label = "Respiratory week range", short = "Week range", type = "numeric", default = 2L,
          min = 0L, max = 10L, step = 1L,
          help = "How far from this time of year, in calendar weeks either side, past matches may come from. 2 means matches from up to 2 weeks earlier or later in the year.",
          advanced = TRUE
        ),
        share_groups = list(
          label = "Share trajectories across groups", short = "Shared groups", type = "logical", default = TRUE,
          help = "On: every group can copy any group's past seasons. Off: each group copies only its own history.",
          advanced = TRUE
        ),
        level_matching = list(
          label = "Also match on how large the season is so far", short = "Season size", type = "logical", default = FALSE,
          help = "Prefers past seasons at a similar level, not just a similar trend. Test it in a comparison before relying on it."
        )
      )
    ),
    newgbqr = list(
      label = "flexGBQR", kind = "standard",
      description = "Machine-learning (gradient boosting) model trained on lagged values and season timing.",
      params = list(
        fit_method = list(
          label = "Fitting speed", short = "Speed", type = "choice", default = "fast",
          choices = c("Quick (recommended)" = "fast", "Thorough (about 6 times slower)" = "full"),
          help = "Quick fits one central model and builds the range from its past errors. In backtests it was as accurate as Thorough or better."
        ),
        model_type = list(
          label = "Learn from", short = "Learns from", type = "choice", default = "global",
          choices = c("All groups together (recommended)" = "global", "Each group separately" = "individual"),
          help = "Learning from all groups together usually helps when each group has only a few seasons.",
          advanced = TRUE
        ),
        num_bags = list(
          label = "Number of resampled model fits (bags)", short = "Bags", type = "numeric", default = 50L,
          min = 10L, max = 100L, step = 1L,
          help = "More bags give smoother forecast ranges but take longer.", advanced = TRUE
        ),
        nrounds = list(
          label = "Boosting rounds", short = "Rounds", type = "numeric", default = 100L,
          min = 10L, max = 300L, step = 10L,
          help = "How many trees each fit adds. More rounds fit the past more closely and can overfit.", advanced = TRUE
        ),
        num_leaves = list(
          label = "Max leaves per tree", short = "Leaves", type = "numeric", default = 11L,
          min = 3L, max = 63L, step = 2L,
          help = "How detailed each tree can be. Larger values capture more interactions and can overfit.", advanced = TRUE
        )
      )
    ),
    starima = list(
      label = "STArima", kind = "standard",
      description = "Seasonal ARIMA with a smooth yearly pattern built from Fourier terms.",
      params = list(
        fourier_k = list(
          label = "Seasonal shape: Fourier terms (K)", short = "K", type = "choice", default = "3",
          choices = c("1 (one smooth wave a year)" = "1", "2" = "2", "3 (recommended)" = "3", "4" = "4", "5" = "5",
                      "6 (sharpest, most flexible)" = "6", "Choose for each group (about 4 times slower)" = "auto"),
          help = "Higher values allow sharper or lopsided seasons but can overfit with few seasons of data. Series under two years use no seasonal pattern."
        )
      )
    ),
    fourcat = list(
      label = "FourCAT", kind = "development",
      description = "Experimental pre-trained neural model. Count data only.",
      params = list()
    )
  )
}

model_catalog_ids <- function(kinds = c("baseline", "standard")) {
  catalog <- model_catalog()
  names(catalog)[vapply(catalog, function(m) m$kind %in% kinds, logical(1))]
}

model_is_baseline <- function(model_id) {
  catalog <- model_catalog()
  vapply(model_id, function(id) identical(catalog[[id]]$kind, "baseline"), logical(1), USE.NAMES = FALSE)
}

# Choices offered only when the editor is opened from a Research tab:
# INFLAenza's spatial structure needs a neighbor graph, which is uploaded on
# Research > INFLAenza. A configuration that already uses one keeps it.
MODEL_CONFIG_RESEARCH_ONLY_CHOICES <- list(interaction = "besagproper")

editor_param_spec <- function(param_name, spec, value, research = FALSE) {
  hidden <- MODEL_CONFIG_RESEARCH_ONLY_CHOICES[[param_name]]
  if (research || is.null(hidden) || !identical(spec$type, "choice")) return(spec)
  spec$choices <- spec$choices[!spec$choices %in% setdiff(hidden, as.character(value))]
  spec
}

# Default members of the combined forecast: one configuration per model (the
# first in the table, normally its recommended settings), leaving out
# baselines and development models. If that leaves fewer than two members
# (e.g. only variants of one model were run), every variant is used so a
# combined forecast can still be built. `labels` are the configurations that
# produced a forecast; `configs` is the configuration table, in its order.
# Users can choose any members under "Customize combined forecast".
default_ensemble_members <- function(labels, configs) {
  rows <- configs[configs$label %in% labels, , drop = FALSE]
  kinds <- vapply(rows$model_id, function(id) model_catalog()[[id]]$kind %||% "", character(1))
  rows <- rows[kinds == "standard", , drop = FALSE]
  one_each <- rows$label[!duplicated(rows$model_id)]
  if (length(one_each) >= 2) one_each else rows$label
}

model_plain_label <- function(model_id) {
  model_catalog()[[model_id]]$label %||% model_id
}

model_param_defaults <- function(model_id) {
  purrr::map(model_catalog()[[model_id]]$params, "default")
}

# Validated, complete settings in catalog order. Configurations are always
# validated as if the data had a population column, so INFLAenza's
# use_offset has ONE canonical default (TRUE = "use it when present");
# fit_process_inla() ignores it when there is no population column.
model_config_params <- function(model_id, params = list()) {
  if (!model_id %in% names(model_catalog())) stop("Unknown model: ", model_id, call. = FALSE)
  retrospective_validate_model_params(model_id, params %||% list(), has_population = TRUE)
}

# Canonical identity of a configuration: two configurations with the same
# model and settings are the same configuration.
model_config_key <- function(model_id, params = list()) {
  retrospective_make_run_id(model_id, model_config_params(model_id, params))
}

model_param_value_label <- function(spec, value) {
  if (identical(spec$type, "logical")) return(if (isTRUE(value)) "on" else "off")
  if (identical(spec$type, "choice") && !is.null(names(spec$choices))) {
    hit <- names(spec$choices)[spec$choices == as.character(value)]
    if (length(hit) == 1 && nzchar(hit)) return(sub(" \\(.*\\)$", "", hit))
  }
  as.character(value)
}

model_param_changes <- function(model_id, params) {
  specs <- model_catalog()[[model_id]]$params
  params <- model_config_params(model_id, params)
  changed <- vapply(names(specs), function(nm) !identical(params[[nm]], specs[[nm]]$default), logical(1))
  names(specs)[changed]
}

# "K: 5 · Speed: Thorough" -- every setting, or only those differing from
# the recommended values. Logical settings read as "Follows level" (on) or
# "Shared groups off" (off).
model_config_summary <- function(model_id, params, only_changed = FALSE) {
  specs <- model_catalog()[[model_id]]$params
  if (length(specs) == 0) return(if (only_changed) "" else "No settings")
  params <- model_config_params(model_id, params)
  nms <- if (only_changed) model_param_changes(model_id, params) else names(specs)
  if (length(nms) == 0) return(if (only_changed) "" else "Recommended settings")
  parts <- vapply(nms, function(nm) {
    spec <- specs[[nm]]
    value <- params[[nm]]
    if (identical(spec$type, "logical")) {
      if (isTRUE(value)) spec$short else paste(spec$short, "off")
    } else {
      paste0(spec$short, ": ", model_param_value_label(spec, value))
    }
  }, character(1))
  paste(parts, collapse = " \u00b7 ")
}

model_config_is_default <- function(model_id, params) {
  length(model_param_changes(model_id, params)) == 0
}

model_config_auto_label <- function(model_id, params) {
  changed <- model_config_summary(model_id, params, only_changed = TRUE)
  if (!nzchar(changed)) model_plain_label(model_id) else paste0(model_plain_label(model_id), " (", changed, ")")
}

empty_model_configs <- function() {
  tibble::tibble(id = character(), model_id = character(), label = character(), params = list(),
                 forecast = logical(), compare = logical())
}

new_model_config <- function(model_id, params = list(), label = NULL, forecast = TRUE, compare = TRUE) {
  params <- model_config_params(model_id, params)
  label <- trimws(label %||% "")
  if (!nzchar(label)) label <- shorten_config_label(model_config_auto_label(model_id, params))
  tibble::tibble(id = model_config_key(model_id, params), model_id = model_id, label = label,
                 params = list(params), forecast = isTRUE(forecast), compare = isTRUE(compare))
}

default_model_configs <- function() {
  dplyr::bind_rows(lapply(model_catalog_ids(), new_model_config))
}

# NULL when `label` is acceptable for a configuration of `model_id`,
# otherwise a sentence saying why not. `exclude_id` is the configuration
# being renamed (it may keep its own label).
model_config_label_problem <- function(label, model_id, configs, exclude_id = NULL) {
  label <- trimws(label %||% "")
  if (!nzchar(label)) return("Give the configuration a name.")
  if (nchar(label) > MODEL_CONFIG_LABEL_MAX) return(paste0("Use a name of ", MODEL_CONFIG_LABEL_MAX, " characters or fewer."))
  if (tolower(label) == "ensemble") return("\"Ensemble\" is reserved for the combined forecast.")
  plain <- vapply(names(model_catalog()), model_plain_label, character(1))
  other_plain <- plain[names(plain) != model_id]
  if (tolower(label) %in% tolower(other_plain)) return(paste0("\"", label, "\" is the name of another model."))
  is_base <- model_is_baseline(model_id)
  has_baseline_word <- grepl("baseline", label, ignore.case = TRUE)
  if (is_base && !has_baseline_word) return("Baseline configurations must keep \"Baseline\" in their name.")
  if (!is_base && has_baseline_word) return("Only baseline models may have \"Baseline\" in their name.")
  others <- configs[configs$id != (exclude_id %||% ""), , drop = FALSE]
  if (tolower(label) %in% tolower(others$label)) return(paste0("Another configuration is already called \"", label, "\"."))
  NULL
}

MODEL_CONFIG_LABEL_MAX <- 80L

# `label` shortened to at most `max_chars` characters, ending in "..." when cut.
shorten_config_label <- function(label, max_chars = MODEL_CONFIG_LABEL_MAX) {
  if (nchar(label) <= max_chars) return(label)
  paste0(trimws(substr(label, 1, max_chars - 3)), "...")
}

# `label` made acceptable: shortened to the length limit (generated names can
# be long, e.g. INFLAenza with several settings changed), then " 2", " 3", ...
# appended while it collides, shortening again to make room for the number.
model_config_unique_label <- function(label, model_id, configs, exclude_id = NULL) {
  candidate <- shorten_config_label(label)
  if (is.null(model_config_label_problem(candidate, model_id, configs, exclude_id))) return(candidate)
  for (i in 2:999) {
    suffix <- paste0(" ", i)
    candidate <- paste0(shorten_config_label(label, MODEL_CONFIG_LABEL_MAX - nchar(suffix)), suffix)
    if (is.null(model_config_label_problem(candidate, model_id, configs, exclude_id))) return(candidate)
  }
  stop("Could not find a free name for ", label, call. = FALSE)
}

# Adds rows (from new_model_config()), skipping any whose settings already
# exist. Returns list(configs, added = ids, duplicates = labels of existing
# configurations the new rows matched).
add_model_configs <- function(configs, new_rows) {
  added <- character()
  duplicates <- character()
  for (i in seq_len(nrow(new_rows))) {
    row <- new_rows[i, ]
    if (row$id %in% configs$id) {
      duplicates <- c(duplicates, configs$label[configs$id == row$id])
      next
    }
    row$label <- model_config_unique_label(row$label, row$model_id, configs)
    # A new variant goes right after the other configurations of its model.
    same_model <- which(configs$model_id == row$model_id)
    at <- if (length(same_model) > 0) max(same_model) else nrow(configs)
    configs <- dplyr::bind_rows(configs[seq_len(at), , drop = FALSE], row,
                                configs[setdiff(seq_len(nrow(configs)), seq_len(at)), , drop = FALSE])
    added <- c(added, row$id)
  }
  list(configs = configs, added = added, duplicates = unique(duplicates))
}

# Explore models runs one variant at a time from a form of settings and an
# optional name. Settings already in the list reuse that configuration (and
# its name); new settings are added to the list. A variant is ticked for
# Generate forecast or comparisons only when asked (`forecast`, `compare`),
# and an existing configuration's ticks are only ever turned on here.
# `reserved` are other names in use (uploaded outside models). Returns
# list(configs, config = the configuration to run, added = TRUE/FALSE,
# renamed_from = the name typed when the settings already existed under
# another name, else NULL).
explore_variant_config <- function(configs, model_id, params, label = "", forecast = FALSE, compare = FALSE,
                                   reserved = character()) {
  label <- trimws(label %||% "")
  row <- new_model_config(model_id, params, label = label, forecast = forecast, compare = compare)
  if (row$id %in% configs$id) {
    at <- which(configs$id == row$id)
    if (isTRUE(forecast)) configs$forecast[[at]] <- TRUE
    if (isTRUE(compare)) configs$compare[[at]] <- TRUE
    existing <- configs$label[[at]]
    renamed_from <- if (nzchar(label) && !identical(tolower(label), tolower(existing))) label
    return(list(configs = configs, config = configs[at, , drop = FALSE], added = FALSE, renamed_from = renamed_from))
  }
  if (nzchar(label)) {
    problem <- model_config_label_problem(label, model_id, configs)
    if (!is.null(problem)) stop(problem, call. = FALSE)
  }
  if (!nzchar(label) && tolower(row$label) %in% tolower(reserved)) {
    # A generated name that an outside model already uses: number it instead.
    taken <- tibble::tibble(id = paste0(".reserved", seq_along(reserved)), model_id = "",
                            label = as.character(reserved))
    row$label <- model_config_unique_label(row$label, model_id, dplyr::bind_rows(configs[, c("id", "model_id", "label")], taken))
  }
  added <- add_model_configs(configs, row)
  config <- added$configs[added$configs$id == row$id, , drop = FALSE]
  if (tolower(config$label) %in% tolower(reserved)) {
    stop("\"", config$label, "\" is the name of an uploaded outside model. Give this variant another name.", call. = FALSE)
  }
  list(configs = added$configs, config = config, added = TRUE, renamed_from = NULL)
}

# Replaces configuration `id` with new settings and/or label, keeping its
# position and ticks. Errors (with a user-facing message) on a duplicate of
# another configuration or an unacceptable label.
update_model_config <- function(configs, id, params, label = NULL) {
  idx <- which(configs$id == id)
  if (length(idx) != 1) stop("That configuration no longer exists.", call. = FALSE)
  model_id <- configs$model_id[[idx]]
  params <- model_config_params(model_id, params)
  new_id <- model_config_key(model_id, params)
  if (new_id != id && new_id %in% configs$id) {
    stop("These settings are the same as \"", configs$label[configs$id == new_id], "\".", call. = FALSE)
  }
  label <- trimws(label %||% "")
  if (!nzchar(label)) {
    # A name the app generated follows the settings; a name the user typed stays.
    old_auto <- model_config_auto_label(model_id, configs$params[[idx]])
    label <- if (identical(configs$label[[idx]], old_auto)) model_config_auto_label(model_id, params) else configs$label[[idx]]
    label <- model_config_unique_label(label, model_id, configs, exclude_id = id)
  }
  problem <- model_config_label_problem(label, model_id, configs, exclude_id = id)
  if (!is.null(problem)) stop(problem, call. = FALSE)
  configs$id[[idx]] <- new_id
  configs$label[[idx]] <- label
  configs$params[[idx]] <- params
  configs
}

remove_model_config <- function(configs, id) {
  configs[configs$id != id, , drop = FALSE]
}

set_model_config_flag <- function(configs, id, field, value) {
  stopifnot(field %in% c("forecast", "compare"))
  configs[[field]][configs$id %in% id] <- isTRUE(value)
  configs
}

MODEL_CONFIG_GRID_LIMIT <- 24L

# "Test several values": `values` is a named list of vectors (one per
# setting; settings left out keep `base`). Returns validated settings lists,
# one per combination, or errors past `limit` combinations.
expand_model_config_grid <- function(model_id, values, base = list(), limit = MODEL_CONFIG_GRID_LIMIT) {
  specs <- model_catalog()[[model_id]]$params
  base <- model_config_params(model_id, base)
  values <- values[names(values) %in% names(specs)]
  values <- lapply(values, function(v) unique(v[!is.na(v)]))
  empty <- names(values)[lengths(values) == 0]
  if (length(empty) > 0) {
    stop("Choose at least one value for: ", paste(vapply(empty, function(nm) specs[[nm]]$label, ""), collapse = ", "), ".", call. = FALSE)
  }
  n <- if (length(values) == 0) 1L else prod(lengths(values))
  if (n > limit) {
    stop("That makes ", n, " configurations; the limit is ", limit, ". Choose fewer values.", call. = FALSE)
  }
  if (length(values) == 0) return(list(base))
  grid <- expand.grid(lapply(values, seq_along), KEEP.OUT.ATTRS = FALSE)
  lapply(seq_len(nrow(grid)), function(i) {
    params <- base
    for (nm in names(values)) params[[nm]] <- values[[nm]][[grid[[nm]][[i]]]]
    model_config_params(model_id, params)
  })
}

# Parses one setting typed as a comma-separated list ("2, 3, 5").
parse_model_param_values <- function(spec, text) {
  parts <- trimws(strsplit(as.character(text %||% ""), ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  if (identical(spec$type, "numeric")) {
    nums <- suppressWarnings(as.numeric(parts))
    if (any(is.na(nums))) stop(spec$label, ": enter whole numbers separated by commas.", call. = FALSE)
    return(nums)
  }
  parts
}

# Comparison engine format (R/retrospective.R).
model_configs_as_run_configs <- function(configs, use = c("compare", "forecast", "all")) {
  use <- match.arg(use)
  if (use != "all") configs <- configs[configs[[use]], , drop = FALSE]
  if (nrow(configs) == 0) {
    return(tibble::tibble(run_id = character(), model_id = character(), model_label = character(),
                          run_label = character(), params = list()))
  }
  tibble::tibble(run_id = configs$id, model_id = configs$model_id,
                 model_label = vapply(configs$model_id, model_plain_label, character(1), USE.NAMES = FALSE),
                 run_label = configs$label, params = configs$params)
}

# Settings that make no difference for the data at hand are set to their
# defaults before configurations are matched: INFLAenza's population offset
# is ignored without a population column, so a saved comparison does not add
# a duplicate of a configuration that differs only there.
params_for_data <- function(model_id, params, has_population = TRUE) {
  params <- params %||% list()
  if (identical(model_id, "inla") && !isTRUE(has_population)) {
    params$use_offset <- model_param_defaults("inla")$use_offset
  }
  params
}

# Reverse of the above, for configurations stored in a saved comparison.
# Models this version no longer knows are skipped.
model_configs_from_run_configs <- function(run_configs, forecast = FALSE, compare = TRUE, has_population = TRUE) {
  if (is.null(run_configs) || nrow(run_configs) == 0) return(empty_model_configs())
  rows <- lapply(seq_len(nrow(run_configs)), function(i) {
    label <- run_configs$run_label[[i]]
    tryCatch(new_model_config(run_configs$model_id[[i]],
                              params_for_data(run_configs$model_id[[i]], run_configs$params[[i]], has_population),
                              label = label, forecast = forecast, compare = compare),
             error = function(e) NULL)
  })
  dplyr::bind_rows(empty_model_configs(), dplyr::bind_rows(rows))
}

# Merges a saved comparison's configurations into the shared table: those it
# contains are ticked for Compare (added if missing), every other one is
# unticked for Compare. Forecast ticks never change.
merge_comparison_configs <- function(configs, run_configs, has_population = TRUE) {
  incoming <- model_configs_from_run_configs(run_configs, forecast = FALSE, compare = TRUE, has_population = has_population)
  configs$compare <- FALSE
  merged <- add_model_configs(configs, incoming)
  merged$configs$compare[merged$configs$id %in% incoming$id] <- TRUE
  merged$configs
}

# Before extending a comparison, give each current configuration the stored
# run id of the configuration with the same settings, so nothing already
# scored is fitted again.
align_run_ids_with_result <- function(run_configs, existing_run_configs, has_population = TRUE) {
  if (is.null(existing_run_configs) || nrow(existing_run_configs) == 0 || nrow(run_configs) == 0) return(run_configs)
  existing_keys <- vapply(seq_len(nrow(existing_run_configs)), function(i) {
    tryCatch(model_config_key(existing_run_configs$model_id[[i]],
                              params_for_data(existing_run_configs$model_id[[i]], existing_run_configs$params[[i]], has_population)),
             error = function(e) NA_character_)
  }, character(1))
  for (i in seq_len(nrow(run_configs))) {
    key <- model_config_key(run_configs$model_id[[i]], params_for_data(run_configs$model_id[[i]], run_configs$params[[i]], has_population))
    hit <- which(existing_keys == key)
    if (length(hit) >= 1) run_configs$run_id[[i]] <- existing_run_configs$run_id[[hit[[1]]]]
  }
  run_configs
}

# Settings file --------------------------------------------------------------

MODEL_CONFIG_FILE_VERSION <- 1L

model_configs_to_json <- function(configs) {
  payload <- list(
    microhub_model_settings = MODEL_CONFIG_FILE_VERSION,
    configurations = lapply(seq_len(nrow(configs)), function(i) {
      list(model = configs$model_id[[i]], name = configs$label[[i]], forecast = configs$forecast[[i]],
           compare = configs$compare[[i]], settings = configs$params[[i]])
    })
  )
  jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE, null = "null")
}

model_configs_from_json <- function(text) {
  payload <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(payload) || is.null(payload$microhub_model_settings) || !is.list(payload$configurations)) {
    stop("This is not a MicroHub model settings file.", call. = FALSE)
  }
  if (length(payload$configurations) == 0) stop("The settings file contains no configurations.", call. = FALSE)
  configs <- empty_model_configs()
  for (item in payload$configurations) {
    model_id <- as.character(item$model %||% "")
    if (!model_id %in% names(model_catalog())) {
      stop("The settings file names an unknown model: \"", model_id, "\".", call. = FALSE)
    }
    settings <- lapply(item$settings %||% list(), function(v) if (is.list(v)) unlist(v) else v)
    row <- tryCatch(new_model_config(model_id, settings, label = item$name,
                                     forecast = isTRUE(item$forecast), compare = isTRUE(item$compare)),
                    error = function(e) stop(model_plain_label(model_id), ": ", conditionMessage(e), call. = FALSE))
    if (row$id %in% configs$id) next
    problem <- model_config_label_problem(row$label, model_id, configs)
    if (!is.null(problem)) stop("\"", row$label, "\": ", problem, call. = FALSE)
    configs <- dplyr::bind_rows(configs, row)
  }
  configs
}

# Applies configurations read from a settings file. "replace" swaps the whole
# list for the file's; "add" keeps the current list and adds the file's
# configurations, skipping any already in it. With tick_compare (loading from
# Test model performance) every loaded configuration, including one that
# was already in the list, is ticked for Compare. Returns list(configs,
# added = ids, duplicates = labels of existing configurations matched).
apply_loaded_model_configs <- function(configs, loaded, mode = c("replace", "add"), tick_compare = FALSE) {
  mode <- match.arg(mode)
  if (identical(mode, "replace")) {
    result <- list(configs = loaded, added = loaded$id, duplicates = character())
  } else {
    result <- add_model_configs(configs, loaded)
  }
  if (isTRUE(tick_compare)) result$configs$compare[result$configs$id %in% loaded$id] <- TRUE
  result
}

# Comparison results -> forecast ---------------------------------------------

# For each model in a comparison, the configuration with the lowest relative
# WIS (raw WIS when no reference model was scored). With target groups, a
# configuration's score is its average across groups weighted by the number
# of forecasts scored. Returns tibble(model_id, run_id, run_label, score).
best_config_per_model <- function(overall_scores, run_configs) {
  pooled <- pooled_config_scores(overall_scores, run_configs)
  if (nrow(pooled) == 0) {
    return(tibble::tibble(model_id = character(), run_id = character(), run_label = character(), score = numeric()))
  }
  pooled |>
    dplyr::group_by(model_id) |>
    dplyr::slice_min(score, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(model_id, run_id, run_label, score)
}

# Every compared configuration's score, pooled over groups (see above).
# Returns tibble(model_id, run_id, run_label, score, metric).
pooled_config_scores <- function(overall_scores, run_configs) {
  empty <- tibble::tibble(model_id = character(), run_id = character(), run_label = character(),
                          score = numeric(), metric = character())
  if (is.null(overall_scores) || nrow(overall_scores) == 0 || is.null(run_configs) || nrow(run_configs) == 0) return(empty)
  metric <- if (all(is.na(overall_scores$mean_relative_wis))) "mean_wis" else "mean_relative_wis"
  overall_scores |>
    dplyr::filter(as.character(model) %in% run_configs$run_label, is.finite(.data[[metric]])) |>
    dplyr::group_by(run_label = as.character(model)) |>
    dplyr::summarise(score = stats::weighted.mean(.data[[metric]], pmax(n_forecast_targets, 1), na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::inner_join(dplyr::select(run_configs, run_id, model_id, run_label), by = "run_label") |>
    dplyr::mutate(metric = metric) |>
    dplyr::select(model_id, run_id, run_label, score, metric)
}

# The best-scoring configuration of every model in a comparison, in the
# comparison's order and ticked for Generate forecast (and Compare): what
# "Download best versions (.json)" saves, for Load settings on Real-time
# forecast. Models with no scored forecasts are left out.
best_configs_for_forecast <- function(overall_scores, run_configs, has_population = TRUE) {
  best <- best_config_per_model(overall_scores, run_configs)
  if (nrow(best) == 0) return(empty_model_configs())
  chosen <- run_configs[run_configs$run_id %in% best$run_id, , drop = FALSE]
  model_configs_from_run_configs(chosen, forecast = TRUE, compare = TRUE, has_population = has_population)
}

# Comparison results -> Real-time forecast in one step. Each configuration in
# `best` (from best_configs_for_forecast()) is ticked for Generate forecast
# and moved first among its model's configurations, so the automatic combined
# forecast (the first configuration of each model, default_ensemble_members())
# uses it. Other versions of the same models stay in the list, unticked for
# Generate forecast; models not in `best` are left as they are. A
# configuration already in the list keeps its name. Returns list(configs,
# used = the names now ticked, in order).
use_best_model_configs <- function(configs, best) {
  used <- character()
  for (i in seq_len(nrow(best))) {
    row <- best[i, ]
    if (row$id %in% configs$id) {
      row <- configs[configs$id == row$id, , drop = FALSE]
      configs <- configs[configs$id != row$id, , drop = FALSE]
    } else {
      row$label <- model_config_unique_label(row$label, row$model_id, configs)
    }
    configs$forecast[configs$model_id == row$model_id] <- FALSE
    row$forecast <- TRUE
    same <- which(configs$model_id == row$model_id)
    at <- if (length(same) > 0) min(same) - 1L else nrow(configs)
    configs <- dplyr::bind_rows(configs[seq_len(at), , drop = FALSE], row,
                                configs[setdiff(seq_len(nrow(configs)), seq_len(at)), , drop = FALSE])
    used <- c(used, row$label)
  }
  list(configs = configs, used = used)
}

# Fitting --------------------------------------------------------------------

# The one place a configuration is fitted. `params` may be partial; missing
# settings take their recommended values. `origin_date` is the first date
# being forecast's reference (STArima only; NULL = a week after the data).
fit_model_config <- function(model_id, params, train_data, horizon, quantiles_needed, seasonality,
                             data_type = "count", neighbor_graph = NULL, season_groups = NULL,
                             origin_date = NULL, progress_callback = NULL) {
  p <- utils::modifyList(model_param_defaults(model_id), params %||% list())
  switch(model_id,
    baseline_regular = fit_process_baseline_flat(df = train_data, weeks_ahead = horizon,
      quantiles_needed = quantiles_needed, data_type = data_type),
    baseline_opt = fit_process_baseline_flat(df = train_data, weeks_ahead = horizon,
      quantiles_needed = quantiles_needed, window_size = 8, data_type = data_type),
    baseline_seasonal = fit_process_baseline_seasonal(clean_data = train_data, fcast_horizon = horizon,
      quantiles_needed = quantiles_needed, seasonality = seasonality, data_type = data_type,
      anchor = isTRUE(p$follow_current_level),
      recalibrate = isTRUE(p$follow_current_level) && isTRUE(p$recalibrate_uncertainty)),
    inla = fit_process_inla(df = train_data, weeks_ahead = horizon, quantiles_needed = quantiles_needed,
      forecast_uncertainty = p$forecast_uncertainty, use_offset = isTRUE(p$use_offset),
      interaction = p$interaction, neighbor_graph = neighbor_graph, seasonal = p$seasonal,
      season_groups = season_groups, data_type = data_type),
    calcopycat = fit_process_calcopycat(df = train_data, fcast_horizon = horizon,
      quantiles_needed = quantiles_needed, recent_weeks_touse = p$recent_weeks_touse,
      resp_week_range = p$resp_week_range, share_groups = isTRUE(p$share_groups),
      level_matching = isTRUE(p$level_matching), seasonality = seasonality, data_type = data_type),
    newgbqr = {
      args <- list(clean_data = train_data, fit_method = p$fit_method, fcast_horizon = horizon,
        quantiles_needed = quantiles_needed, num_bags = as.integer(p$num_bags), bag_frac_samples = 0.7,
        nrounds = as.integer(p$nrounds), num_leaves = as.integer(p$num_leaves), seasonality = seasonality,
        model_type = p$model_type, data_type = data_type)
      if (!is.null(progress_callback)) args$progress_callback <- progress_callback
      do.call(fit_process_flexgbqr, args)
    },
    starima = fit_process_starima(clean_data = train_data, fcast_horizon = horizon,
      quantiles_needed = quantiles_needed, fourier_k = p$fourier_k,
      origin_date = origin_date %||% (max(as.Date(train_data$date), na.rm = TRUE) + 7L),
      lambda_data = NULL, data_type = data_type),
    fourcat = fit_process_fourcat(clean_data = train_data, fcast_horizon = horizon,
      quantiles_needed = quantiles_needed, zone = seasonality, data_type = data_type),
    stop("Unknown model: ", model_id, call. = FALSE)
  )
}

# Configurations of the same model whose comparison forecasts came out
# exactly the same, e.g. a STArima K that has no effect because the series is
# under two years long. Returns a list of label vectors (one per set).
identical_config_forecasts <- function(forecasts, run_configs) {
  if (is.null(forecasts) || nrow(forecasts) == 0 || is.null(run_configs) || nrow(run_configs) == 0) return(list())
  forecasts <- as.data.frame(forecasts)
  key_cols <- setdiff(names(forecasts), c("model", "value"))
  canon <- function(label) {
    df <- forecasts[as.character(forecasts$model) == label, , drop = FALSE]
    if (nrow(df) == 0) return(NULL)
    df <- df[do.call(order, lapply(df[key_cols], as.character)), c(key_cols, "value"), drop = FALSE]
    rownames(df) <- NULL
    df[] <- lapply(df, function(col) if (is.factor(col)) as.character(col) else col)
    df
  }
  sets <- list()
  for (model_id in unique(run_configs$model_id)) {
    labels <- run_configs$run_label[run_configs$model_id == model_id]
    if (length(labels) < 2) next
    frames <- lapply(labels, canon)
    keep <- !vapply(frames, is.null, logical(1))
    labels <- labels[keep]
    frames <- frames[keep]
    done <- rep(FALSE, length(labels))
    for (i in seq_along(labels)) {
      if (done[i]) next
      same <- which(vapply(seq_along(labels), function(j) !done[j] && isTRUE(all.equal(frames[[i]], frames[[j]], check.attributes = FALSE)), logical(1)))
      done[same] <- TRUE
      if (length(same) > 1) sets[[length(sets) + 1]] <- labels[same]
    }
  }
  sets
}

# Non-baseline models with more than one configuration ticked for `use`
# ("forecast" or "compare"): each configuration is a separate member of the
# combined forecast, so such a model counts several times. Named integer
# vector, model label -> number of configurations.
multi_variant_models <- function(configs, use = c("forecast", "compare")) {
  use <- match.arg(use)
  ticked <- configs[configs[[use]] & !model_is_baseline(configs$model_id), , drop = FALSE]
  counts <- table(ticked$model_id)
  counts <- counts[counts > 1]
  stats::setNames(as.integer(counts), vapply(names(counts), model_plain_label, character(1)))
}

# A model-fitting error in plain language, without the internal call trail.
plain_fit_error <- function(message) {
  message <- sub("\\s*\\(raised in:.*$", "", message)
  message <- trimws(gsub("\\s+", " ", message))
  if (grepl("no historical analogs", message, ignore.case = TRUE)) {
    return("there are not enough past seasons to match this many weeks of recent trend; try fewer weeks")
  }
  if (grepl("could not fit a model", message, ignore.case = TRUE)) {
    return("the model could not be fitted to this series (often too short, gappy or near zero)")
  }
  message
}

# One sentence per configuration that failed in a comparison, e.g.
# "Copycat (Trend weeks: 20) failed for Delaware on 5 of 5 forecast dates and
# is not scored: there are not enough past seasons ...".
comparison_failure_notes <- function(failures, scored_labels, n_dates) {
  if (is.null(failures) || nrow(failures) == 0) return(character())
  failures <- as.data.frame(failures)
  vapply(unique(as.character(failures$model)), function(label) {
    rows <- failures[as.character(failures$model) == label, , drop = FALSE]
    groups <- unique(stats::na.omit(regmatches(rows$message, regexpr("(?<=group ')[^']+(?=')", rows$message, perl = TRUE))))
    n_failed <- dplyr::n_distinct(rows$reference_date)
    reason <- plain_fit_error(rows$message[[1]])
    paste0(label, " failed", if (length(groups) > 0) paste0(" for ", paste(groups, collapse = ", ")),
           " on ", n_failed, if (is.finite(n_dates) && n_dates > 0) paste0(" of ", n_dates), " forecast week",
           if (n_failed == 1 && !(is.finite(n_dates) && n_dates > 1)) "" else "s",
           if (label %in% scored_labels) " and is only partly scored" else " and is not scored",
           ": ", reason, ".")
  }, character(1), USE.NAMES = FALSE)
}

# Keeps stored forecasts in step with the configuration list after it changes
# (a configuration removed, renamed, edited or replaced by Load settings).
# `results` is a named list (configuration id -> forecast table whose `model`
# column is the label). A forecast whose id is gone is dropped; one whose
# configuration was renamed takes the new name. `members` are the combined
# forecast's member labels: renamed ones follow, and the combined forecast is
# flagged invalid when one of its members lost its forecast.
reconcile_model_results <- function(results, configs, members = NULL) {
  dropped <- character()
  renamed <- character()
  members_valid <- TRUE
  for (id in names(results)) {
    df <- results[[id]]
    old_label <- if (NROW(df) > 0 && "model" %in% names(df)) as.character(df$model[[1]]) else NA_character_
    hit <- configs$label[configs$id == id]
    if (length(hit) != 1) {
      results[[id]] <- NULL
      if (!is.na(old_label)) {
        dropped <- c(dropped, old_label)
        if (old_label %in% members) members_valid <- FALSE
      }
      next
    }
    if (!is.na(old_label) && !identical(old_label, hit)) {
      kept_attrs <- attributes(df)[setdiff(names(attributes(df)), c("names", "row.names", "class"))]
      df$model <- hit
      for (nm in names(kept_attrs)) attr(df, nm) <- kept_attrs[[nm]]
      cfg <- attr(df, "microhub_config")
      if (!is.null(cfg) && NROW(cfg) == 1) {
        cfg$label <- hit
        attr(df, "microhub_config") <- cfg
      }
      results[[id]] <- df
      if (!is.null(members)) members[members == old_label] <- hit
      renamed <- c(renamed, setNames(hit, old_label))
    }
  }
  list(results = results, members = members, members_valid = members_valid,
       dropped = dropped, renamed = renamed)
}
