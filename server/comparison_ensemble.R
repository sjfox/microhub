# Compare past performance: scoring reference and ensemble =================

# Which model the comparison scores against, and building an ensemble from
# the models it ran. The page state and group helpers live in
# server/retrospective.R.

# Pull out the scoring reference relevant to one group -- the currently
# selected one by default, or an explicit `group_value` (used to loop over
# every group). `result$scoring_reference` is a plain single value for an
# ungrouped run, or a named vector (group value -> resolved reference
# model) for a grouped one -- see combine_retrospective_group_results().
current_group_scoring_reference <- function(result, group_value = selected_retrospective_group()) {
  if (is.null(result)) {
    return(NULL)
  }
  if (is.null(group_value) || is.null(names(result$scoring_reference))) {
    return(result$scoring_reference)
  }
  result$scoring_reference[[group_value]] %||% NULL
}

# What to seed retrospective$scoring_reference_choice with right after a
# run/load completes -- the value that was actually resolved (for the first
# group, if grouped; every group starts out resolving to the same requested
# reference model by construction, differing only if a specific group's own
# fallback kicked in). Pure function of `result`; does not read
# retrospective$scoring_reference_choice itself.
retrospective_initial_scoring_reference <- function(result) {
  if (is.null(result)) {
    return(character())
  }
  ref <- result$scoring_reference
  if (!is.null(names(ref)) && length(ref) > 0) {
    return(unname(ref[[1]]))
  }
  ref %||% character()
}

# The single global Scoring Reference (baseline model) choice, applied to
# every group at once -- mirrors retrospective$ensemble_members. Returns
# character() if nothing has ever been resolved yet (no result at all);
# callers display "Regular Baseline" as the fallback label in that case.
global_scoring_reference_choice <- function() {
  retrospective$scoring_reference_choice %||% character()
}

# Groups whose ACTUAL resolved scoring reference differs from the single
# global choice above -- the chosen baseline didn't complete there, so that
# group fell back to something else. Shared by the Retrospective Summary
# card's "Except: ..." note and the pooled Overall Score Summary card's own
# caveat (see output$retrospective_overall_pooled_card_ui below), both of
# which need to warn the user about the same underlying situation: a
# per-group Relative WIS and the pooled table's Relative WIS for the same
# model are only guaranteed comparable when every group actually scored
# against the same reference model.
retrospective_scoring_reference_exceptions <- function(result, scoring_reference_choice) {
  is_grouped <- !is.null(retrospective_result_group_col())
  if (is_grouped && !is.null(result) && !is.null(names(result$scoring_reference))) {
    resolved <- result$scoring_reference
    resolved[!is.na(resolved) & resolved != scoring_reference_choice]
  } else {
    character()
  }
}

# Every model that completed successfully in AT LEAST ONE group (union, not
# intersection) -- deliberately NOT group_scoped(), since the ensemble
# member picker draws from every group at once (see
# output$retrospective_ensemble_controls_ui and the global
# input$run_retrospective_ensemble handler below). A group that didn't
# happen to complete a given member just skips it when the ensemble is
# rebuilt for that group.
completed_retrospective_model_labels_across_groups <- reactive({
  result <- retrospective$result
  successes <- result$successes
  if (is.null(result) || is.null(successes) || nrow(successes) == 0) {
    return(character())
  }

  successes |>
    dplyr::filter(model != "Ensemble") |>
    dplyr::distinct(model) |>
    dplyr::arrange(model) |>
    dplyr::pull(model)
})

output$retrospective_ensemble_controls_ui <- renderUI({
  result <- retrospective$result
  if (is.null(result)) {
    return(NULL)
  }
  # Both controls below are global settings applied to every retrospective
  # group at once (see global_scoring_reference_choice() and
  # retrospective$ensemble_members), so they're computed from every group's
  # forecasts combined -- never group_scoped() to just the one currently
  # being viewed.
  all_forecasts <- result$forecasts

  completed_labels <- completed_retrospective_model_labels_across_groups()
  non_baseline_labels <- completed_labels[!is_retrospective_baseline_model(completed_labels)]
  available_score_references <- retrospective_available_reference_models(all_forecasts)
  scoring_reference <- retrospective_resolve_reference_model(
    forecasts = all_forecasts,
    run_configs = result$run_configs,
    requested_reference_model = global_scoring_reference_choice()
  )
  scoring_control <- if (length(available_score_references) > 0) {
    tagList(
      selectInput(
        "retrospective_scoring_reference",
        "Baseline Model (Scoring Reference)",
        choices = available_score_references,
        selected = scoring_reference,
        width = "100%"
      ),
      helpText(
        "Applies to every dataset at once -- relative WIS everywhere is measured against this model. ",
        "A dataset where it didn't complete falls back automatically (see the summary above for exceptions)."
      )
    )
  } else {
    NULL
  }

  if (length(completed_labels) < 2) {
    return(tagList(
      tags$hr(style = "margin:10px 0;"),
      scoring_control,
      div(
        class = "alert alert-info",
        style = "padding:8px 12px; margin-top:10px;",
        tags$strong("Combined forecast unavailable. "),
        "At least two model configurations must complete successfully."
      )
    ))
  }

  # Default to non-baseline models, same as the live Ensemble tab -- but keep
  # every completed model (baselines included) selectable, so a user can
  # deliberately add a baseline to the ensemble. The choices span every
  # group (any model that completed anywhere), and membership is now a
  # single global selection -- "Run Ensemble" applies it to every group at
  # once, so the ensemble always means the same set of models regardless of
  # which group is currently being viewed.
  current_members <- retrospective$ensemble_members %||% character()
  selected <- intersect(current_members, completed_labels)
  if (length(selected) == 0) {
    selected <- if (length(non_baseline_labels) > 0) non_baseline_labels else completed_labels
  }
  selected_method <- retrospective$result$ensemble_method %||% "median"

  tagList(
    tags$hr(style = "margin:10px 0;"),
    scoring_control,
    radioButtons(
      "retrospective_ensemble_method",
      "Combining method",
      choices = c(
        "Median (per quantile)"         = "median",
        "Mean (per quantile)"           = "mean",
        "Blend distributions (wider ranges)"  = "linear_pool"
      ),
      selected = selected_method,
      inline = TRUE
    ),
    selectizeInput(
      "retrospective_ensemble_models",
      "Models in the combined forecast",
      choices = completed_labels,
      selected = selected,
      multiple = TRUE,
      width = "100%"
    ),
    actionButton(
      "run_retrospective_ensemble",
      "Rebuild combined forecast"
    ),
    helpText(
      "Rebuilds the combined forecast for every dataset at once from these members -- ",
      "a dataset where one of them didn't complete just leaves it out of ",
      "that dataset's combined forecast."
    )
  )
})

# Apply a single global Scoring Reference (baseline model) choice to EVERY
# group at once -- mirrors the global "Run Ensemble" handler below, so "the
# baseline" always means the same model no matter which group is being
# viewed. A group missing the requested model still resolves via
# retrospective_resolve_reference_model()'s normal fallback chain (its own
# resolved value can then legitimately differ -- see the caveat shown in the
# all-groups summary), rather than failing outright.
observeEvent(input$retrospective_scoring_reference, {
  req(retrospective$result, retrospective$raw_data)
  result <- retrospective$result

  # Skip when this is just the control re-rendering with its already-current
  # value (e.g. after an unrelated result update), not an actual user pick.
  if (identical(global_scoring_reference_choice(), input$retrospective_scoring_reference)) {
    return(invisible(NULL))
  }

  group_col <- retrospective_result_group_col()
  group_values <- if (is.null(group_col)) list(NULL) else as.list(retrospective_result_groups())

  for (group_value in group_values) {
    group_forecasts <- group_scoped(result$forecasts, group_value)

    group_scoring_reference <- retrospective_resolve_reference_model(
      forecasts = group_forecasts,
      run_configs = result$run_configs,
      requested_reference_model = input$retrospective_scoring_reference
    )
    group_scores <- score_retrospective_forecasts(
      group_forecasts,
      group_scoped_raw_data(group_value),
      reference_model = group_scoring_reference
    )

    result$scores$rows <- retrospective_replace_group_rows(result$scores$rows, group_col, group_value, group_scores$rows)
    result$scores$overall <- retrospective_replace_group_rows(result$scores$overall, group_col, group_value, group_scores$overall)
    result$scores$by_target_group <- retrospective_replace_group_rows(
      result$scores$by_target_group, group_col, group_value, group_scores$by_target_group
    )
    result$scores$by_forecast_date <- retrospective_replace_group_rows(
      result$scores$by_forecast_date, group_col, group_value, group_scores$by_forecast_date
    )

    if (!is.null(group_col) && !is.null(group_value)) {
      updated_reference <- result$scoring_reference %||% character()
      updated_reference[[group_value]] <- group_scoring_reference
      result$scoring_reference <- updated_reference
    } else {
      result$scoring_reference <- group_scoring_reference
    }
  }

  retrospective$scoring_reference_choice <- input$retrospective_scoring_reference
  retrospective$result <- rewrite_retrospective_output_files(result)
  enable("download_retrospective_zip")
}, ignoreInit = TRUE)

# Whether the currently globally-selected ensemble members actually
# co-occur (>= 2 of them completed) within at least one single group's
# results. A count across all groups isn't enough: two models that each
# completed only in different groups would give every group's rebuild zero
# ensemble rows (build_retrospective_ensemble() needs 2+ members in that
# group's own forecasts), while the ensemble settings were still recorded as
# though it succeeded. Ungrouped runs have no group_col to split by, so the
# global count is already the right check there.
retrospective_ensemble_members_co_occur_in_any_group <- function(members, result) {
  members <- members %||% character()
  if (length(members) < 2 || is.null(result) || is.null(result$successes) || nrow(result$successes) == 0) {
    return(FALSE)
  }

  successes <- result$successes |> dplyr::filter(model %in% members)
  group_col <- result$group_col

  if (is.null(group_col) || !group_col %in% names(successes)) {
    return(dplyr::n_distinct(successes$model) >= 2)
  }

  per_group_counts <- successes |>
    dplyr::distinct(.data[[group_col]], model) |>
    dplyr::count(.data[[group_col]], name = "n_members")

  nrow(per_group_counts) > 0 && any(per_group_counts$n_members >= 2)
}

observe({
  toggleState(
    "run_retrospective_ensemble",
    condition = retrospective_ensemble_members_co_occur_in_any_group(
      input$retrospective_ensemble_models,
      retrospective$result
    )
  )
})

# Rebuild the ensemble for EVERY group at once, from the same chosen member
# labels + method -- so "the ensemble" always means the same set of models
# no matter which group is being viewed, rather than each group carrying
# whatever was last built while it happened to be the selected one. A group
# missing 2+ of the chosen members simply ends up with no Ensemble rows for
# this rebuild (build_retrospective_ensemble() returns NULL in that case)
# instead of being left with a stale Ensemble built from a different member
# set. Rescoring uses the global Scoring Reference choice (also applied to
# every group -- see global_scoring_reference_choice()), so both global
# settings stay consistent with each other after either one is touched.
# Rebuilds the combined forecast of every group from `members` and rescores,
# then rewrites the saved comparison's files. Used by "Rebuild combined
# forecast" and after extending a comparison. Returns, per group, whether a
# combined forecast was produced.
rebuild_comparison_ensemble <- function(members, method) {
  result <- retrospective$result
  group_col <- retrospective_result_group_col()
  group_values <- if (is.null(group_col)) list(NULL) else as.list(retrospective_result_groups())
  group_produced_ensemble <- logical(0)

  for (group_value in group_values) {
    group_forecasts <- group_scoped(result$forecasts, group_value)
    individual_forecasts <- group_forecasts |>
      dplyr::filter(model != "Ensemble")

    ensemble_result <- build_retrospective_ensemble(
      individual_forecasts,
      ensemble_members = members,
      method = method,
      data_type = comparison_result_data_type(group_value)
    )
    has_ensemble <- !is.null(ensemble_result) && nrow(ensemble_result) > 0
    group_produced_ensemble <- c(group_produced_ensemble, has_ensemble)

    updated_group_forecasts <- if (has_ensemble) {
      dplyr::bind_rows(individual_forecasts, ensemble_result)
    } else {
      individual_forecasts
    }
    result$forecasts <- retrospective_replace_group_rows(result$forecasts, group_col, group_value, updated_group_forecasts)

    ensemble_successes <- if (has_ensemble) {
      ensemble_result |>
        dplyr::summarize(rows = dplyr::n(), .by = reference_date) |>
        dplyr::mutate(
          run_id = "ensemble",
          model_id = "ensemble",
          model = "Ensemble",
          .after = reference_date
        ) |>
        dplyr::select(reference_date, run_id, model_id, model, rows)
    } else {
      NULL
    }

    updated_group_successes <- group_scoped(result$successes, group_value) |>
      dplyr::filter(model != "Ensemble") |>
      dplyr::bind_rows(ensemble_successes) |>
      dplyr::arrange(reference_date, model)
    result$successes <- retrospective_replace_group_rows(result$successes, group_col, group_value, updated_group_successes)

    group_scoring_reference <- retrospective_resolve_reference_model(
      forecasts = updated_group_forecasts,
      run_configs = result$run_configs,
      requested_reference_model = global_scoring_reference_choice()
    )
    group_scores <- score_retrospective_forecasts(
      updated_group_forecasts,
      group_scoped_raw_data(group_value),
      reference_model = group_scoring_reference
    )
    result$scores$rows <- retrospective_replace_group_rows(result$scores$rows, group_col, group_value, group_scores$rows)
    result$scores$overall <- retrospective_replace_group_rows(result$scores$overall, group_col, group_value, group_scores$overall)
    result$scores$by_target_group <- retrospective_replace_group_rows(
      result$scores$by_target_group, group_col, group_value, group_scores$by_target_group
    )
    result$scores$by_forecast_date <- retrospective_replace_group_rows(
      result$scores$by_forecast_date, group_col, group_value, group_scores$by_forecast_date
    )

    if (!is.null(group_col) && !is.null(group_value)) {
      updated_reference <- result$scoring_reference %||% character()
      updated_reference[[group_value]] <- group_scoring_reference
      result$scoring_reference <- updated_reference
    } else {
      result$scoring_reference <- group_scoring_reference
    }
  }

  retrospective$ensemble_members <- members
  result$ensemble_models <- members
  result$ensemble_method <- method

  retrospective$result <- rewrite_retrospective_output_files(result)
  enable("download_retrospective_zip")
  group_produced_ensemble
}

observeEvent(input$run_retrospective_ensemble, {
  req(retrospective$result, retrospective$raw_data)
  req(length(input$retrospective_ensemble_models) >= 2)
  # Defense in depth: the "Run Ensemble" button is only ever enabled when
  # retrospective_ensemble_members_co_occur_in_any_group() is TRUE (see the
  # toggleState() observer above), but req() here guards against acting on
  # a stale click if the result changed out from under the button between
  # render and click.
  req(retrospective_ensemble_members_co_occur_in_any_group(input$retrospective_ensemble_models, retrospective$result))

  group_produced_ensemble <- rebuild_comparison_ensemble(input$retrospective_ensemble_models, input$retrospective_ensemble_method)

  # The toggleState()/req() checks above only guarantee the chosen members
  # co-occur in AT LEAST ONE group -- a group missing 2+ of them still ends
  # up with zero ensemble rows for this rebuild by design (see the comment
  # above this handler), which is expected for a single such group but
  # worth a heads-up if it happened to be every group in this run.
  if (length(group_produced_ensemble) > 0 && !any(group_produced_ensemble)) {
    showNotification(
      "The combined forecast produced no rows for any group -- none of the selected members completed together in the same group.",
      type = "warning",
      duration = 8
    )
  } else if (length(group_produced_ensemble) > 1 && !all(group_produced_ensemble)) {
    showNotification(
      paste0(
        "The combined forecast was rebuilt, but ", sum(!group_produced_ensemble), " of ",
        length(group_produced_ensemble), " dataset(s) had fewer than 2 of the selected members complete, ",
        "so those groups have no combined forecast."
      ),
      type = "warning",
      duration = 8
    )
  }
})

