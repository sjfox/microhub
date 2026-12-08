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

# One dataset at a time when the file has several (server/data_setup.R).
comparison_data_shown <- data_panel_selection("comparison_", retrospective, comparison_datasets,
                                              zone = reactive(input$retrospective_seasonality),
                                              data_type = retrospective_data_type)
comparison_selected_group <- data_group_picker("comparison_data_group", comparison_data_shown$groups)

comparison_last_data_date <- reactive({
  req(retrospective$raw_data)
  max(as.Date(retrospective$raw_data$date))
})

comparison_evaluation_window <- reactive({
  dates <- tryCatch(selected_retrospective_reference_dates(), error = function(e) NULL)
  if (length(dates) == 0) return(NULL)
  range(as.Date(dates))
})

render_data_plots(
  ids = list(time_series = "comparison_time_series_plot", season = "comparison_resp_season_plot",
             preview = "comparison_data_preview"),
  data = comparison_data_shown$data, forecast_date = comparison_last_data_date,
  seasonality = comparison_data_shown$zone,
  data_to_drop = reactive(input_or_default(input$retrospective_data_to_drop, "0 weeks")),
  group = comparison_selected_group, evaluation_window = comparison_evaluation_window)

# The comparison's training series with seasons left out, as on Data & run.
comparison_training_data <- reactive({
  req(length(input$retrospective_excluded_seasons) > 0, comparison_data_shown$data())
  df <- retrospective_drop_incomplete_tail(comparison_data_shown$data(), comparison_safeguards()$data_to_drop)
  df$date <- as.Date(df$date)
  remove_seasons(df, comparison_safeguards()$excluded_seasons, comparison_data_shown$zone())
})
render_training_series("comparison_", reactive(input$retrospective_excluded_seasons), comparison_training_data,
                       comparison_data_shown$data_type, comparison_selected_group)

# Example data ---------------------------------------------------------------

use_comparison_example <- function() {
  process_retrospective_upload(list(name = COMPARISON_EXAMPLE_NAME,
                                    datapath = file.path(getwd(), "data", COMPARISON_EXAMPLE_FILE)),
                               country = EXAMPLE_COUNTRY)
  req(isTRUE(retrospective$valid_data))
  updateRadioButtons(session, "retrospective_data_type", selected = "count")
  updateSelectInput(session, "retrospective_start_week", selected = COMPARISON_EXAMPLE_WEEKS[[1]])
  updateSelectInput(session, "retrospective_end_week", selected = COMPARISON_EXAMPLE_WEEKS[[2]])
  updateSelectInput(session, "retrospective_data_to_drop", selected = "0 weeks")
  set_comparison_training_settings(character(), TRUE)
}
observeEvent(input$load_comparison_example, {
  if (!ask_before_replacing(retrospective, list(kind = "example"), !is.null(retrospective$result),
                            "confirm_retrospective_file_upload", replace_comparison_text)) {
    use_comparison_example()
  }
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
