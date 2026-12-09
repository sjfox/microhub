# Compare past performance: results and export =============================

# The summary, plots, score tables and saved-comparison download. The page
# state and group helpers live in server/retrospective.R.

# The all-groups Retrospective Summary -- deliberately NEVER group_scoped():
# every field here covers every retrospective group at once (or the one
# implicit "group" for an ungrouped upload), so a user gets the full health
# picture of a multi-country run without clicking through each group one at
# a time. Per-group detail (which specific group has trouble, its own score
# tables) lives in the Individual Group section further down instead.
output$retrospective_run_summary_ui <- renderUI({
  result <- retrospective$result
  if (is.null(result)) {
    return(tags$p(
      class = "plot-helper-text",
      "Run retrospective forecasts to summarize model performance across past forecast weeks."
    ))
  }

  group_col <- retrospective_result_group_col()
  is_grouped <- !is.null(group_col)
  all_groups <- if (is_grouped) retrospective_result_groups() else character()

  all_successes <- result$successes
  all_failures <- result$failures
  all_forecasts <- result$forecasts

  completed_dates <- bind_rows(
    all_successes |> select(reference_date),
    all_failures |> select(reference_date)
  ) |>
    distinct(reference_date) |>
    arrange(reference_date) |>
    pull(reference_date)

  forecast_date_label <- if (length(completed_dates) == 0) {
    "No forecast weeks completed"
  } else if (length(completed_dates) == 1) {
    format(completed_dates, "%Y-%m-%d")
  } else {
    paste0(
      format(min(completed_dates), "%Y-%m-%d"),
      " to ",
      format(max(completed_dates), "%Y-%m-%d"),
      " (",
      length(completed_dates),
      " dates)"
    )
  }

  target_dates <- all_forecasts |>
    distinct(target_end_date) |>
    arrange(target_end_date) |>
    pull(target_end_date) |>
    as.Date()

  target_date_label <- if (length(target_dates) == 0) {
    "No target dates predicted"
  } else if (length(target_dates) == 1) {
    format(target_dates, "%Y-%m-%d")
  } else {
    paste0(
      format(min(target_dates), "%Y-%m-%d"),
      " to ",
      format(max(target_dates), "%Y-%m-%d")
    )
  }

  attempted_models <- bind_rows(
    all_successes |> select(model),
    all_failures |> select(model)
  ) |>
    distinct(model) |>
    arrange(model) |>
    pull(model)

  # Per-model success breakdown ACROSS GROUPS: for a grouped run, "succeeded"
  # is no longer a single flat list, since a model can succeed in some
  # groups and fail in others -- e.g. "INFLAenza: 3/4 groups (failed in
  # CountryB)" surfaces that without having to click into every group.
  model_breakdown_rows <- if (is_grouped) {
    lapply(attempted_models, function(m) {
      # `all_successes$model == m` is NA (not FALSE) for every row whenever
      # `m` is NA -- and indexing a vector with an all-NA logical mask
      # returns one NA per row rather than dropping them, so
      # unique(as.character(...)) collapsed that down to a single NA_
      # character_ "match" instead of zero. That silently produced a
      # self-contradictory line ("NA: succeeded in 1/N groups (failed in
      # all)": n_succeeded read 1 from the stray NA while missing_in still
      # listed every group). A model name should never actually be NA in
      # practice, but treat it explicitly as "never succeeded anywhere"
      # rather than let the comparison's NA-propagation produce a bogus
      # count. The `!is.na(all_successes$model)` guard covers the mirror
      # case of a non-NA `m` against a corrupted NA row in `all_successes`.
      succeeded_in <- if (is.na(m)) {
        character(0)
      } else {
        unique(as.character(all_successes[[group_col]][!is.na(all_successes$model) & all_successes$model == m]))
      }
      missing_in <- setdiff(all_groups, succeeded_in)
      list(model = m, n_succeeded = length(succeeded_in), n_total = length(all_groups), missing_in = sort(missing_in))
    })
  } else {
    list()
  }

  successful_models <- all_successes |>
    distinct(model) |>
    arrange(model) |>
    pull(model)

  failed_models <- all_failures |>
    distinct(model) |>
    arrange(model) |>
    pull(model)

  n_failures <- nrow(all_failures)
  status_class <- if (n_failures > 0) "alert alert-warning" else "alert alert-success"
  failure_items <- if (n_failures > 0) {
    all_failures |>
      arrange(reference_date, model) |>
      mutate(
        summary = paste0(
          if (is_grouped) paste0("[", .data[[group_col]], "] ") else "",
          format(as.Date(reference_date), "%Y-%m-%d"),
          " - ",
          model,
          ": ",
          message
        )
      ) |>
      pull(summary)
  } else {
    character()
  }
  shown_failure_items <- head(failure_items, 8)
  remaining_failures <- max(0, length(failure_items) - length(shown_failure_items))

  # Scoring reference is a single global choice (see
  # global_scoring_reference_choice()), but a specific group can still
  # legitimately resolve to something else if it never completed the
  # requested model -- surface that instead of hiding it.
  scoring_reference_choice <- global_scoring_reference_choice() %||% "Regular Baseline"
  scoring_reference_exceptions <- retrospective_scoring_reference_exceptions(result, scoring_reference_choice)

  tagList(
    div(
      class = status_class,
      style = "padding:10px 12px; margin-bottom:8px;",
      tags$strong("Retrospective run complete"),
      tags$dl(
        style = "display:grid; grid-template-columns:max-content 1fr; column-gap:12px; row-gap:4px; margin:8px 0 0 0;",
        if (nzchar(retrospective$run_name %||% "")) tagList(
          tags$dt("Session name"),
          tags$dd(style = "margin:0;", tags$strong(retrospective$run_name))
        ),
        if (is_grouped) tagList(
          tags$dt("Retrospective groups"),
          tags$dd(style = "margin:0;", length(all_groups))
        ) else tagList(
          tags$dt("Country"),
          tags$dd(style = "margin:0;", paste0(result$safeguards$country %||% "Not recorded",
            " (Zone ", input_or_default(input$retrospective_seasonality, "E"), ")"))
        ),
        tags$dt("Data type"),
        tags$dd(style = "margin:0;", if (identical(retrospective_data_type(), "proportion")) "Proportion (0-1)" else "Counts"),
        tags$dt("Weeks ahead"),
        tags$dd(style = "margin:0;", input_or_default(input$retrospective_horizon, "")),
        tags$dt("Recent incomplete weeks excluded"),
        tags$dd(style = "margin:0;", result$safeguards$data_to_drop %||% 0L),
        tags$dt("Growth limit"),
        tags$dd(style = "margin:0;", {
          sg <- result$safeguards
          if (isTRUE(sg$growth_cap)) "On (implausibly fast growth limited)" else "Off"
        }),
        tags$dt("Seasons left out of training"),
        tags$dd(style = "margin:0;", {
          sg <- result$safeguards
          if (length(sg$excluded_seasons) == 0) "None"
          else paste(season_label(sg$excluded_seasons, input_or_default(input$retrospective_seasonality, "E")), collapse = ", ")
        }),
        tags$dt("Forecast weeks run"),
        tags$dd(style = "margin:0;", forecast_date_label),
        tags$dt("Weeks forecast (targets)"),
        tags$dd(style = "margin:0;", target_date_label),
        tags$dt("Models run"),
        tags$dd(style = "margin:0;", if (length(attempted_models) > 0) paste(attempted_models, collapse = ", ") else "None"),
        if (!is_grouped) tagList(
          tags$dt("Succeeded"),
          tags$dd(style = "margin:0;", if (length(successful_models) > 0) paste(successful_models, collapse = ", ") else "None")
        ),
        tags$dt("Baseline model (Scoring Reference)"),
        tags$dd(
          style = "margin:0;",
          tagList(
            scoring_reference_choice,
            if (length(scoring_reference_exceptions) > 0) {
              tags$span(
                style = "display:block; font-size:.8em; color:#8a6d3b;",
                paste0(
                  "Except: ",
                  paste(
                    paste0(names(scoring_reference_exceptions), " (", scoring_reference_exceptions, ")"),
                    collapse = ", "
                  ),
                  " -- chosen baseline didn't complete there."
                )
              )
            }
          )
        ),
        tags$dt(if (is_grouped) "Combined forecast members (all groups)" else "Combined forecast members"),
        tags$dd(
          style = "margin:0;",
          {
            ensemble_members <- retrospective$ensemble_members %||% character()
            if (length(ensemble_members) > 0) paste(ensemble_members, collapse = ", ") else "No combined forecast"
          }
        ),
        tags$dt("Combining method"),
        tags$dd(
          style = "margin:0;",
          if (length(result$ensemble_models) > 0) ensemble_method_label(result$ensemble_method %||% "median") else "—"
        ),
        tags$dt("Failures"),
        tags$dd(style = "margin:0;", if (n_failures > 0) paste0(n_failures, " failed model-date-dataset run(s)") else "None")
      ),
      if (length(model_breakdown_rows) > 0) {
        tagList(
          tags$hr(style = "margin:8px 0;"),
          tags$strong("Model completion across groups"),
          tags$ul(
            style = "margin:6px 0 0 0; padding-left:18px;",
            lapply(model_breakdown_rows, function(row) {
              tags$li(
                paste0(
                  row$model, ": succeeded in ", row$n_succeeded, "/", row$n_total, " groups",
                  if (length(row$missing_in) > 0) paste0(" (failed in ", paste(row$missing_in, collapse = ", "), ")") else ""
                )
              )
            })
          )
        )
      },
      if (length(failed_models) > 0) {
        tagList(
          tags$hr(style = "margin:8px 0;"),
          tags$strong("Failed forecasts"),
          tags$ul(
            style = "margin:6px 0 0 0; padding-left:18px;",
            lapply(shown_failure_items, tags$li)
          ),
          if (remaining_failures > 0) {
            tags$p(
              style = "margin:6px 0 0 0; font-size:.875em;",
              paste0("Plus ", remaining_failures, " additional failure(s).")
            )
          }
        )
      }
    )
  )
})

retrospective_plot_model_choices <- reactive({
  result <- retrospective$result
  group_forecasts <- group_scoped(result$forecasts)
  if (is.null(result) || is.null(group_forecasts) || nrow(group_forecasts) == 0) {
    return(character())
  }

  group_forecasts |>
    dplyr::filter(output_type == "quantile") |>
    dplyr::distinct(model) |>
    dplyr::arrange(model) |>
    dplyr::pull(model)
})

output$retrospective_plot_model_ui <- renderUI({
  choices <- retrospective_plot_model_choices()
  if (length(choices) < 2) {
    return(NULL)
  }

  selectInput(
    "retrospective_plot_model",
    "Forecast plot: model",
    choices = model_display_choices(choices),
    selected = if ("Ensemble" %in% choices) "Ensemble" else choices[[1]],
    width = "100%"
  )
})

# One target group at a time, or all together when there are at most
# MAX_GROUPS_PER_PLOT (R/plot.R).
comparison_plot_groups <- target_group_picker("comparison_plot_group", reactive({
  forecasts <- group_scoped(retrospective$result$forecasts)
  if (is.null(forecasts) || nrow(forecasts) == 0) return(character())
  sort(unique(as.character(forecasts$target_group)))
}), label = "Forecast plot: target group")

output$retrospective_ensemble_forecast_plot <- renderPlot({
  req(retrospective$result, retrospective$raw_data)
  groups <- comparison_plot_groups()
  forecasts <- group_scoped(retrospective$result$forecasts)
  actual <- group_scoped_raw_data()
  if (length(groups) > 0) {
    forecasts <- forecasts[as.character(forecasts$target_group) %in% groups, , drop = FALSE]
    actual <- actual[as.character(actual$target_group) %in% groups, , drop = FALSE]
  }

  plot_retrospective_ensemble_forecasts(
    forecasts = forecasts,
    actual_data = actual,
    forecast_stride = 3L,
    selected_model = input$retrospective_plot_model
  )
}, height = function() forecast_plot_height(max(1L, length(comparison_plot_groups())), scale = 1.25),
  res = FORECAST_PLOT_SCREEN_RES)

observeEvent(input$comparison_go_export_plots, nav_select("compare_nav", "export"))

# 3. Export > Download plots (.pdf): every Results plot, for every dataset.
comparison_plot_pdf_pages <- function() {
  result <- retrospective$result
  datasets <- retrospective_result_groups()
  if (length(datasets) <= 1) datasets <- list(NULL)
  unlist(lapply(datasets, function(dataset) {
    scoped <- function(tbl) {
      tbl <- group_scoped(tbl, dataset)
      group_col <- retrospective_result_group_col()
      if (!is.null(tbl) && !is.null(group_col) && group_col %in% names(tbl)) tbl <- tbl[, setdiff(names(tbl), group_col), drop = FALSE]
      tbl
    }
    comparison_plot_pages(
      forecasts = scoped(result$forecasts),
      actual_data = group_scoped_raw_data(dataset),
      by_target_group = scoped(result$scores$by_target_group),
      by_forecast_date = scoped(result$scores$by_forecast_date),
      reference_model = current_group_scoring_reference(result, dataset) %||% "Regular Baseline",
      data_type = retrospective_data_type(),
      dataset = dataset)
  }), recursive = FALSE)
}

observe({
  toggleState("download_comparison_plots_pdf", condition = !is.null(retrospective$result) &&
                NROW(retrospective$result$forecasts) > 0 && !isTRUE(comparison_job$busy))
  toggleState("download_comparison_model_settings", condition = !is.null(retrospective$result) &&
                NROW(retrospective$result$run_configs) > 0 && !isTRUE(comparison_job$busy))
})

output$download_comparison_plots_pdf <- downloadHandler(
  filename = function() {
    result <- retrospective$result
    paste0(if (is.null(result)) "comparison" else basename(result$output_dir), "-plots.pdf")
  },
  content = function(file) {
    req(retrospective$result)
    pages <- withProgress(message = "Drawing the plots", value = 0.3, comparison_plot_pdf_pages())
    write_model_plots_pdf(lapply(pages, function(plot) list(plot = plot)), file, width = 11, height = 8.5)
  }
)

output$retrospective_forecast_plot_message_ui <- renderUI({
  req(retrospective$result, retrospective$raw_data)

  plot_data <- retrospective_ensemble_plot_data(
    forecasts = group_scoped(retrospective$result$forecasts),
    actual_data = group_scoped_raw_data(),
    forecast_stride = 3L,
    selected_model = input$retrospective_plot_model
  )

  req(!is.na(plot_data$model))

  if (isTRUE(plot_data$is_ensemble)) {
    return(NULL)
  }

  div(
    class = "alert alert-info",
    style = "padding:8px 12px; margin-bottom:10px;",
    tags$strong("No combined forecast was generated. "),
    "Showing ",
    tags$strong(plot_data$model),
    " instead. Select at least two completed model configurations in the summary panel to build a combined forecast."
  )
})

output$retrospective_status_table <- renderDT({
  result <- retrospective$result
  req(result)

  successes <- group_scoped_drop(result$successes) |>
    mutate(status = "Complete", message = "") |>
    select(reference_date, model, status, rows, message)

  failures <- group_scoped_drop(result$failures) |>
    mutate(status = "Failed", rows = 0L) |>
    select(reference_date, model, status, rows, message)

  status <- bind_rows(successes, failures) |>
    arrange(reference_date, model)

  datatable(status, rownames = FALSE, filter = "top", selection = "none")
})

output$retrospective_files_table <- renderDT({
  result <- retrospective$result
  req(result)

  datatable(group_scoped(result$files), rownames = FALSE, filter = "top", selection = "none")
})

format_retrospective_score_summary <- function(score_tbl, data_type = "count") {
  # Raw WIS lives on the same scale as `value` itself -- a proportion-scale
  # (0-1) series produces WIS values one to two orders of magnitude smaller
  # than a count-scale series, so rounding to 2 decimals the way count mode
  # does would collapse most proportion-mode WIS values to "0.00". Relative
  # WIS/log WIS/coverage are all already scale-invariant ratios or
  # percentages and don't need this.
  wis_digits <- if (identical(data_type, "proportion")) 4 else 2
  score_tbl |>
    mutate(
      across(any_of(c("reference_date")), ~ format(as.Date(.x), "%Y-%m-%d")),
      mean_wis = round(mean_wis, wis_digits),
      mean_relative_wis = round(mean_relative_wis, 3),
      mean_log_wis = round(mean_log_wis, 3),
      mean_relative_log_wis = round(mean_relative_log_wis, 3),
      coverage_50 = round(100 * coverage_50, 1),
      coverage_95 = round(100 * coverage_95, 1),
      model = display_model_name(model)
    ) |>
    rename(
      `Forecast week` = any_of("reference_date"),
      `Target group` = any_of("target_group"),
      Model = model,
      WIS = mean_wis,
      `Relative WIS` = mean_relative_wis,
      `Log WIS` = mean_log_wis,
      `Relative log WIS` = mean_relative_log_wis,
      `50% coverage (target 50%)` = coverage_50,
      `95% coverage (target 95%)` = coverage_95,
      `Forecasts scored` = n_forecast_targets
    )
}

# `highlight_best`: bold + tint the row(s) with the lowest relative WIS (or
# lowest raw WIS, if no reference model is available) so the best performer
# doesn't require scanning the whole table. When the table also breaks out
# by `target_group` or `reference_date` (the Target Groups / Forecast Dates
# tabs), "best" is computed WITHIN each of those subgroups rather than
# across the whole table -- those columns are detected automatically from
# `score_tbl`'s own shape, so this one function serves the Overall table,
# the pooled all-groups table, and both of the other two tabs.
retrospective_score_summary_table <- function(score_tbl, highlight_best = TRUE, data_type = "count", detailed = TRUE) {
  subgroup_vars <- intersect(c("target_group", "reference_date"), names(score_tbl))
  best_col <- if (all(is.na(score_tbl$mean_relative_wis))) "mean_wis" else "mean_relative_wis"

  highlight_best <- isTRUE(highlight_best) && dplyr::n_distinct(score_tbl$n_forecast_targets) == 1L
  if (highlight_best) {
    scored <- if (length(subgroup_vars) > 0) {
      score_tbl |> dplyr::group_by(dplyr::across(dplyr::all_of(subgroup_vars)))
    } else {
      score_tbl
    }
    score_tbl <- scored |>
      dplyr::mutate(
        is_best = is.finite(.data[[best_col]]) &
          .data[[best_col]] == suppressWarnings(min(.data[[best_col]], na.rm = TRUE))
      ) |>
      dplyr::ungroup()
  } else {
    score_tbl$is_best <- FALSE
  }

  display_tbl <- format_retrospective_score_summary(score_tbl |> dplyr::select(-is_best), data_type = data_type)
  if (!isTRUE(detailed)) {
    display_tbl <- display_tbl |> dplyr::select(any_of(c("Model", "Target group", "Forecast week", "Relative WIS",
                                                         "95% coverage (target 95%)", "Forecasts scored")))
  }
  display_tbl$is_best <- score_tbl$is_best
  is_best_col_index <- which(names(display_tbl) == "is_best") - 1L

  # Per-column filter boxes only in the detailed (all metrics) view; the
  # standard view stays a plain, sortable table.
  dt <- datatable(
    display_tbl,
    rownames = FALSE,
    filter = if (isTRUE(detailed)) "top" else "none",
    selection = "none",
    options = list(
      pageLength = 10,
      scrollX = TRUE,
      columnDefs = list(list(visible = FALSE, targets = is_best_col_index))
    )
  )
  coverage_cols <- intersect(c("50% coverage (target 50%)", "95% coverage (target 95%)"), names(display_tbl))
  # One decimal place throughout ("90.0%", not "90%" beside "89.2%"); the
  # values stay numeric so the column still sorts correctly.
  if (length(coverage_cols) > 0) {
    dt <- formatCurrency(dt, coverage_cols, currency = "%", before = FALSE, digits = 1, mark = "")
  }

  if (highlight_best) {
    dt <- dt |>
      formatStyle(
        columns = "Model",
        valueColumns = "is_best",
        target = "row",
        fontWeight = styleEqual(c(TRUE, FALSE), c("bold", "normal")),
        backgroundColor = styleEqual(c(TRUE, FALSE), c("#e7f5ea", "white"))
      )
  }
  dt
}

output$retrospective_score_overall_table <- renderDT({
  req(retrospective$result)
  score_tbl <- group_scoped_drop(retrospective$result$scores$overall)
  req(nrow(score_tbl) > 0)

  retrospective_score_summary_table(detailed = isTRUE(input$comparison_all_metrics), score_tbl, data_type = retrospective_data_type())
})

# Wraps the whole "Overall Score Summary (All Groups)" card -- hidden
# entirely for an ungrouped (single-country) run OR a grouped upload that
# happens to resolve to exactly one distinct group value, where a table
# "pooled across every group" would just be an exact duplicate of the
# per-group Overall tab below it. Checking retrospective_result_group_col()
# alone (whether a group column exists at all) isn't enough for this --
# a group COLUMN can exist with only one distinct value in it.
# A few plain sentences above the score table (retrospective_plain_summary()
# in R/retrospective.R), for the group currently shown.
output$retrospective_plain_summary_ui <- renderUI({
  result <- retrospective$result
  req(result)
  score_tbl <- group_scoped_drop(result$scores$overall)
  forecasts <- group_scoped(result$forecasts)
  n_dates <- if (!is.null(forecasts) && "reference_date" %in% names(forecasts)) {
    dplyr::n_distinct(forecasts$reference_date)
  } else {
    NA_integer_
  }
  sentences <- retrospective_plain_summary(
    score_tbl,
    reference_model = current_group_scoring_reference(result),
    n_dates = n_dates
  )
  if (length(sentences) == 0) return(NULL)
  tags$div(class = "alert alert-light comparison-summary", style = "font-size: 1.05em;",
           tags$strong("In short. "), paste(sentences, collapse = " "))
})

output$retrospective_overall_pooled_card_ui <- renderUI({
  result <- retrospective$result
  req(result, retrospective_result_group_col())
  req(length(retrospective_result_groups()) > 1)

  scoring_reference_choice <- global_scoring_reference_choice() %||% "Regular Baseline"
  scoring_reference_exceptions <- retrospective_scoring_reference_exceptions(result, scoring_reference_choice)

  card(
    card_header("Overall Score Summary (All Datasets)"),
    tags$p(
      class = "plot-helper-text",
      "Every model's score pooled across every dataset -- weighted by how many forecast targets each dataset contributed, not averaged dataset-by-dataset. Choose a dataset above to see its own breakdown."
    ),
    if (length(scoring_reference_exceptions) > 0) {
      tags$p(
        class = "plot-helper-text",
        style = "color:#8a6d3b;",
        tags$strong("Note: "),
        paste0(
          "Relative WIS here uses '", scoring_reference_choice, "' as the reference for every dataset. ",
          length(scoring_reference_exceptions), " dataset(s) (",
          paste(names(scoring_reference_exceptions), collapse = ", "),
          ") actually scored against a different fallback baseline because '", scoring_reference_choice,
          "' didn't complete there -- Relative WIS for the same model can legitimately differ between this ",
          "pooled table and that dataset's own table."
        )
      )
    },
    DTOutput("retrospective_score_overall_pooled_table", fill = FALSE)
  )
})

# One row per model, pooled across every retrospective group -- see
# summarize_retrospective_scores_pooled_across_groups() for why this pools
# already-scored rows rather than re-running hubEvals across groups. Uses
# the SAME literal global Scoring Reference choice for every group's
# contribution here, which is NOT always the same reference a given group's
# OWN per-group Overall tab used to compute ITS relative WIS -- a group
# whose actual resolved reference fell back to something else (see
# retrospective_scoring_reference_exceptions() and the caveat rendered
# above when that happens) scored its own rows against that fallback, not
# this table's chosen reference. So this table's Relative WIS for a model
# is only guaranteed to line up with that model's Relative WIS in a
# specific group's Overall tab when that group is NOT one of the
# exceptions -- it is comparable ACROSS MODELS within this pooled table
# either way, since every model here is being compared to the exact same
# literal reference.
output$retrospective_score_overall_pooled_table <- renderDT({
  result <- retrospective$result
  req(result, retrospective_result_group_col())
  req(length(retrospective_result_groups()) > 1)
  reference_model <- global_scoring_reference_choice() %||% "Regular Baseline"
  score_tbl <- summarize_retrospective_scores_pooled_across_groups(result$scores$rows, reference_model)
  req(nrow(score_tbl) > 0)

  retrospective_score_summary_table(detailed = isTRUE(input$comparison_all_metrics), score_tbl, data_type = retrospective_data_type())
})

# Small caption for the Individual Group section: the Scoring Reference is
# a single global choice (see global_scoring_reference_choice()), but the
# group currently being viewed may have resolved to something else if it
# never completed the requested model -- shown here so it's clear which
# baseline THIS group's score tables below were actually measured against.
output$retrospective_group_scoring_reference_note_ui <- renderUI({
  result <- retrospective$result
  req(result)

  chosen <- global_scoring_reference_choice() %||% "Regular Baseline"
  resolved <- current_group_scoring_reference(result) %||% chosen

  tags$p(
    class = "plot-helper-text",
    style = "margin-bottom:4px;",
    if (identical(chosen, resolved)) {
      paste0("Scored against baseline: ", resolved)
    } else {
      paste0(
        "Scored against baseline: ", resolved,
        " (the global choice, ", chosen, ", didn't complete in this dataset)"
      )
    }
  )
})

comparison_target_group_scores <- reactive({
  req(retrospective$result)
  score_tbl <- group_scoped_drop(retrospective$result$scores$by_target_group)
  req(nrow(score_tbl) > 0)
  score_tbl
})

output$retrospective_score_target_group_plot <- renderPlot({
  plot_retrospective_target_group_scores(
    comparison_target_group_scores(),
    reference_model = current_group_scoring_reference(retrospective$result),
    data_type = retrospective_data_type()
  )
}, height = function() {
  score_tbl <- tryCatch(comparison_target_group_scores(), error = function(e) NULL)
  if (is.null(score_tbl)) return(520)
  round(1.25 * retrospective_target_group_plot_height(dplyr::n_distinct(score_tbl$target_group), dplyr::n_distinct(score_tbl$model)))
}, res = FORECAST_PLOT_SCREEN_RES)

output$retrospective_score_forecast_date_plot <- renderPlot({
  req(retrospective$result)
  score_tbl <- group_scoped_drop(retrospective$result$scores$by_forecast_date)
  req(nrow(score_tbl) > 0)

  plot_retrospective_forecast_date_scores(
    score_tbl,
    reference_model = current_group_scoring_reference(retrospective$result)
  )
}, height = 500, res = FORECAST_PLOT_SCREEN_RES)

output$download_retrospective_zip <- downloadHandler(
  filename = function() {
    result <- retrospective$result
    if (is.null(result)) {
      return("retrospective.zip")
    }

    paste0(basename(result$output_dir), ".zip")
  },
  content = function(file) {
    req(retrospective$result$zip_path)
    file.copy(retrospective$result$zip_path, file, overwrite = TRUE)
  }
)
