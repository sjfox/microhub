# Test model performance > 1. Data & setup: the data being compared ========
# The same plots as Real-time forecast > Data & run, drawn from the
# comparison's own dataset, with the past forecast weeks shaded.

output$comparison_has_data <- reactive(isTRUE(retrospective$valid_data) && !is.null(retrospective$raw_data))
outputOptions(output, "comparison_has_data", suspendWhenHidden = FALSE)

output$comparison_data_empty_ui <- renderUI({
  if (isTRUE(retrospective$valid_data) && !is.null(retrospective$raw_data)) return(NULL)
  div(class = "empty-state", h3("Your data will appear here"),
      p("Upload weekly data, try the example data, use the real-time forecast's data, or open a saved comparison. The plots here show the weeks that will be forecast and scored."))
})

comparison_data_groups <- reactive({
  req(retrospective$raw_data)
  sort(unique(as.character(retrospective$raw_data$target_group)))
})

observeEvent(comparison_data_groups(), {
  groups <- comparison_data_groups()
  current <- isolate(input$comparison_data_group)
  updateSelectizeInput(session, "comparison_data_group", choices = groups,
                       selected = if (!is.null(current) && current %in% groups) current else groups[[1]])
})

move_comparison_data_group <- function(step) {
  groups <- comparison_data_groups()
  at <- match(input$comparison_data_group, groups)
  if (is.na(at)) at <- 1L
  updateSelectizeInput(session, "comparison_data_group", selected = groups[[(at - 1L + step) %% length(groups) + 1L]])
}
observeEvent(input$previous_comparison_data_group, move_comparison_data_group(-1L))
observeEvent(input$next_comparison_data_group, move_comparison_data_group(1L))

comparison_selected_group <- reactive({
  group <- input$comparison_data_group
  req(group, group %in% comparison_data_groups())
  group
})

comparison_last_data_date <- reactive({
  req(retrospective$raw_data)
  max(as.Date(retrospective$raw_data$date))
})

comparison_evaluation_window <- reactive({
  dates <- tryCatch(selected_retrospective_reference_dates(), error = function(e) NULL)
  if (length(dates) == 0) return(NULL)
  range(as.Date(dates))
})

output$comparison_time_series_plot <- renderPlot({
  plot_uploaded_time_series(
    raw_data = retrospective$raw_data,
    forecast_date = comparison_last_data_date(),
    data_to_drop = input_or_default(input$retrospective_data_to_drop, "0 weeks"),
    target_group = comparison_selected_group(),
    evaluation_window = comparison_evaluation_window()
  )
})

output$comparison_resp_season_plot <- renderPlot({
  req(input$retrospective_seasonality)
  plot_uploaded_resp_season_series(
    raw_data = retrospective$raw_data,
    forecast_date = comparison_last_data_date(),
    seasonality = input$retrospective_seasonality,
    data_to_drop = input_or_default(input$retrospective_data_to_drop, "0 weeks"),
    target_group = comparison_selected_group()
  )
})

output$comparison_data_preview <- renderDT({
  req(retrospective$raw_data)
  datatable(retrospective$raw_data |> dplyr::arrange(dplyr::desc(date)), rownames = FALSE, filter = "top", selection = "none")
})

# The comparison's training series with seasons left out, as on Data & run.
comparison_training_data <- reactive({
  req(length(input$retrospective_excluded_seasons) > 0, retrospective$raw_data, input$retrospective_seasonality)
  df <- retrospective_drop_incomplete_tail(retrospective$raw_data, comparison_safeguards()$data_to_drop)
  df$date <- as.Date(df$date)
  remove_seasons(df, comparison_safeguards()$excluded_seasons, input$retrospective_seasonality)
})
output$comparison_training_series_ui <- renderUI({
  req(length(input$retrospective_excluded_seasons) > 0)
  training_series_card("comparison_season_join_warning_ui", "comparison_training_series_plot")
})
output$comparison_season_join_warning_ui <- renderUI(
  season_join_warning(attr(comparison_training_data(), "season_joins"), retrospective_data_type()))
output$comparison_training_series_plot <- renderPlot(
  plot_training_series(comparison_training_data(), comparison_selected_group()))

# Example data ---------------------------------------------------------------

use_comparison_example <- function() {
  process_retrospective_upload(list(name = COMPARISON_EXAMPLE_NAME,
                                    datapath = file.path(getwd(), "data", COMPARISON_EXAMPLE_FILE)))
  req(isTRUE(retrospective$valid_data))
  updateRadioButtons(session, "retrospective_data_type", selected = "count")
  updateSelectizeInput(session, "retrospective_country_select", selected = EXAMPLE_COUNTRY)
  updateSelectInput(session, "retrospective_start_week", selected = COMPARISON_EXAMPLE_WEEKS[[1]])
  updateSelectInput(session, "retrospective_end_week", selected = COMPARISON_EXAMPLE_WEEKS[[2]])
  updateSelectInput(session, "retrospective_data_to_drop", selected = "0 weeks")
  set_comparison_training_settings(character(), TRUE)
}
observeEvent(input$load_comparison_example, {
  if (!is.null(retrospective$result)) {
    retrospective$pending_upload <- list(example = TRUE)
    showModal(modalDialog(title = "Use the example data?",
      "This replaces the comparison shown here. Save it first under 3. Export if you need to keep it.",
      footer = tagList(modalButton("Keep comparison"), actionButton("confirm_retrospective_file_upload", "Use example"))))
  } else use_comparison_example()
})

# Running and finished comparisons ------------------------------------------

# The progress and stop button are on 2. Results; the setup column says so.
output$comparison_job_setup_ui <- renderUI({
  if (!isTRUE(comparison_job$busy)) return(NULL)
  div(class = "alert alert-info mt-2", role = "status",
      "The comparison is running. Progress is shown under ",
      actionLink("goto_comparison_results", "2. Results"), ".")
})
observeEvent(input$goto_comparison_results, nav_select("compare_nav", "results", session = session))

output$comparison_export_status_ui <- renderUI({
  if (is.null(retrospective$result)) {
    return(helpText("Run or open a comparison first."))
  }
  if (isTRUE(comparison_job$busy)) helpText("Wait for the comparison to finish before saving.")
})
